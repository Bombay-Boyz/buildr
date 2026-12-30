-- |
-- Module      : Buildr.Term
-- Description : Unified brick/vty alternate-screen terminal UI and source excerpt snapshots.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Runs the single unified interactive view over @brick@ and @vty-crossplatform@
-- (alternate screen, line diffing, native resize and key parsing). Updates live
-- via a 'BChan' and stays open after build completion with the final outcome in
-- the header until the user presses @q@.
module Buildr.Term
  ( TermEvent (..)
  , TermName (..)
  , TermState (..)
  , runUnifiedBrickUi
  , captureDiagnosticExcerpts
  , captureDiagnosticExcerptsWithDirs
  ) where

import Brick.AttrMap (AttrMap, attrMap, attrName)
import Brick.BChan (BChan)
import Brick.Main (App (..), customMain, halt, neverShowCursor, suspendAndResume)
import Brick.Types (BrickEvent (..), EventM, ViewportType (Vertical), Widget, get, put)
import Brick.Widgets.Border (hBorder, vBorder)
import Brick.Widgets.Core
  ( Padding (Max)
  , hBox
  , hLimitPercent
  , padRight
  , txt
  , txtWrap
  , vBox
  , viewport
  , visible
  , withAttr
  )
import Buildr.Analytics
  ( BuildReport
  , DiagnosticKey
  , SourceExcerpt (..)
  , diagnosticIdentity
  )
import Buildr.Event (DiagnosticPayload (diagSpan), SourceSpan (..), UnitId)
import Buildr.Exception (tryIO)
import Buildr.Model (DiagnosticRecord (drPayload, drUnit))
import Buildr.Utf8 (readUtf8File)
import Buildr.View.Render (ViewFrame (..), renderUnifiedFrame)
import Buildr.View.State
  ( FocusNode
  , ViewAction (..)
  , ViewState (..)
  , applyViewAction
  , initialViewState
  , syncRowOrder
  )
import Control.Exception (displayException)
import Control.Monad (filterM, when)
import Data.Foldable (for_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Graphics.Vty (Attr, Event (..), Key (..), Modifier (..), defAttr, standout, withStyle)
import Graphics.Vty.Config (defaultConfig)
import Graphics.Vty.CrossPlatform (mkVty)
import System.Directory (doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.Process (callProcess)

-- | Resource names for @brick@ scrollable viewports.
data TermName
  = RnTree
  | RnInspector
  deriving stock (Eq, Ord, Show)

-- | Custom events pushed from the build orchestration thread into @brick@.
data TermEvent
  = TeReport !BuildReport
  | TeBuildFinished !BuildReport

-- | Combined @brick@ application state.
data TermState = TermState
  { tsReport :: !BuildReport
  , tsView :: !ViewState
  }

focusedAttr :: Attr
focusedAttr = withStyle defAttr standout

-- | Runs the unified @brick@/@vty@ UI until the user presses @q@ (or @Ctrl-C@).
-- On 'TeBuildFinished', updates to the final report and remains open so the
-- user can inspect errors, phases, critical path, and source excerpts.
runUnifiedBrickUi :: BChan TermEvent -> Int -> Int -> BuildReport -> IO ViewState
runUnifiedBrickUi chan initCols initRows initRep = do
  let initView = syncRowOrder initRep (initialViewState initCols initRows)
      initState = TermState{tsReport = initRep, tsView = initView}
      app =
        App
          { appDraw = drawApp
          , appChooseCursor = neverShowCursor
          , appHandleEvent = handleAppEvent
          , appStartEvent = pure ()
          , appAttrMap = const defaultAttrMap
          }
      vtyBuilder = mkVty defaultConfig
  finalState <- customMain (Just vtyBuilder) (Just chan) app initState
  pure (tsView finalState)

defaultAttrMap :: AttrMap
defaultAttrMap =
  attrMap
    defAttr
    [ (attrName "focused", focusedAttr)
    ]

drawApp :: TermState -> [Widget TermName]
drawApp st =
  let frame = renderUnifiedFrame (tsReport st) (tsView st)
      headerW = vBox (map txt (vfHeader frame))
      treeRows = map drawTreeRow (vfTree frame)
      treeW =
        if null treeRows
          then txt "No modules discovered yet."
          else viewport RnTree Vertical (vBox treeRows)
      inspW = viewport RnInspector Vertical (vBox (map drawInspectorLine (vfInspector frame)))
      bodyW
        | vfSideBySide frame =
            hBox [hLimitPercent 48 treeW, vBorder, inspW]
        | vsInspectorOpen (tsView st) =
            inspW
        | otherwise =
            treeW
      footerW = txt (vfFooter frame)
   in [vBox [headerW, hBorder, bodyW, hBorder, footerW]]

drawInspectorLine :: Text -> Widget TermName
drawInspectorLine t
  | T.null t = txt " "
  | otherwise = txtWrap t

drawTreeRow :: (FocusNode, Text, Bool) -> Widget TermName
drawTreeRow (_node, label, isFocused) =
  let w = padRight Max (txt label)
   in if isFocused then visible (withAttr (attrName "focused") w) else w

handleAppEvent :: BrickEvent TermName TermEvent -> EventM TermName TermState ()
handleAppEvent = \case
  AppEvent (TeReport rep) -> do
    st <- get
    let vs' = syncRowOrder rep (tsView st)
    put st{tsReport = rep, tsView = vs'}
  AppEvent (TeBuildFinished rep) -> do
    st <- get
    let vs' = (syncRowOrder rep (tsView st)){vsBuildCompleted = True}
    put st{tsReport = rep, tsView = vs'}
  VtyEvent (EvResize cols rows) -> applyAndCheck (VaResize cols rows)
  VtyEvent (EvKey key mods) -> do
    st <- get
    for_ (translateKey (vsSearchActive (tsView st)) key mods) applyAndCheck
  _ -> pure ()
 where
  applyAndCheck act = do
    st <- get
    let vs' = applyViewAction (tsReport st) act (tsView st)
    case vsOpenEditor vs' of
      Just (fp, ln) -> do
        let cleared = vs'{vsOpenEditor = Nothing}
        suspendAndResume $ do
          notice <- launchEditorSafe fp ln
          pure st{tsView = cleared{vsStatusNotice = notice}}
      Nothing -> do
        put st{tsView = vs'}
        when (vsShouldQuit vs') halt

-- | Launches @$VISUAL@ / @$EDITOR@ (falling back to @vi@) without a shell,
-- surfacing any missing executable or launch failure as a status notice (IMP-U07).
launchEditorSafe :: FilePath -> Int -> IO (Maybe Text)
launchEditorSafe fp ln = do
  mVis <- lookupEnv "VISUAL"
  mEd <- lookupEnv "EDITOR"
  let raw = case (mVis, mEd) of
        (Just v, _) | not (null v) -> v
        (_, Just e) | not (null e) -> e
        _ -> "vi"
  case words raw of
    [] -> pure (Just "editor command is empty")
    (exe : baseArgs) -> do
      mFound <- findExecutable exe
      case mFound of
        Nothing -> pure (Just ("editor not found: " <> T.pack exe))
        Just fullExe -> do
          exists <- doesFileExist fp
          if not exists
            then pure (Just ("file not found: " <> T.pack fp))
            else do
              eRes <- tryIO (callProcess fullExe (baseArgs <> ["+" <> show (max 1 ln), fp]))
              pure $ case eRes of
                Right () -> Nothing
                Left err -> Just ("editor failed: " <> T.pack (displayException err))

translateKey :: Bool -> Key -> [Modifier] -> Maybe ViewAction
translateKey searching key mods
  | MCtrl `elem` mods && key == KChar 'c' = Just VaQuit
  | searching = case key of
      KEsc -> Just VaSearchCancel
      KEnter -> Just VaSearchAccept
      KBS -> Just VaSearchBackspace
      KChar ch -> Just (VaSearchChar ch)
      _ -> Nothing
  | otherwise = case key of
      KUp -> Just VaUp
      KDown -> Just VaDown
      KRight -> Just VaOpen
      KEnter -> Just VaOpen
      KLeft -> Just VaBack
      KEsc -> Just VaBack
      KChar 'q' -> Just VaQuit
      KChar 'e' -> Just VaOpenEditor
      KChar 'n' -> Just VaNextError
      KChar 'c' -> Just VaCriticalPath
      KChar 'd' -> Just VaDiagnostics
      KChar 'h' -> Just VaHistory
      KChar '/' -> Just VaSearchStart
      KChar 'f' -> Just VaToggleFailedOnly
      KChar 't' -> Just VaToggleWarnings
      _ -> Nothing

-- | Captures bounded source excerpts from disk for diagnostics whose files exist.
-- Any read error is captured in 'seError' instead of being silently ignored.
captureDiagnosticExcerpts :: [DiagnosticRecord] -> IO (Map DiagnosticKey SourceExcerpt)
captureDiagnosticExcerpts = captureDiagnosticExcerptsWithDirs Map.empty

-- | Variant of 'captureDiagnosticExcerpts' that resolves relative paths against
-- the owning unit's package directory from @plan.json@ (or a unique match across
-- known local package directories when the unit is unknown).
captureDiagnosticExcerptsWithDirs :: Map UnitId FilePath -> [DiagnosticRecord] -> IO (Map DiagnosticKey SourceExcerpt)
captureDiagnosticExcerptsWithDirs pkgDirs recs = do
  pairs <- mapM readOne recs
  pure (Map.fromList pairs)
 where
  resolvePath mUid fp = do
    direct <- doesFileExist fp
    if direct
      then pure (Just fp)
      else case mUid >>= (`Map.lookup` pkgDirs) of
        Just d -> do
          let cand = d </> fp
          ok <- doesFileExist cand
          if ok then pure (Just cand) else uniqueMatch fp
        Nothing -> uniqueMatch fp
  uniqueMatch fp = do
    hits <- filterM doesFileExist [d </> fp | d <- Map.elems pkgDirs]
    pure $ case hits of
      [one] -> Just one
      _ -> Nothing
  readOne rec = do
    let k = diagnosticIdentity rec
        sp = diagSpan (drPayload rec)
        fp = spanFile sp
    if null fp || spanStartLine sp <= 0
      then pure (k, SourceExcerpt fp (spanStartLine sp) [] (Just "no source location reported"))
      else do
        mPath <- resolvePath (drUnit rec) fp
        case mPath of
          Nothing -> pure (k, SourceExcerpt fp (spanStartLine sp) [] (Just "file not found on disk"))
          Just resolved -> do
            eTxt <- tryIO (readUtf8File resolved)
            case eTxt of
              Left err ->
                pure (k, SourceExcerpt fp (spanStartLine sp) [] (Just (T.pack (displayException err))))
              Right content ->
                let allLines = zip [1 :: Int ..] (T.lines content)
                    lo = max 1 (spanStartLine sp - 2)
                    hi = max (spanStartLine sp) (spanEndLine sp) + 2
                    excerptLines = [(n, l) | (n, l) <- allLines, n >= lo, n <= hi]
                 in pure (k, SourceExcerpt fp lo excerptLines Nothing)
