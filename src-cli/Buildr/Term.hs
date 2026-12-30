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
-- the header until the user presses @q@. Applies 'Buildr.Theme.Theme' roles
-- degraded cleanly to the active 'Buildr.Theme.ColorDepth'.
module Buildr.Term
  ( TermEvent (..)
  , TermName (..)
  , TermState (..)
  , buildThemeAttrMap
  , runUnifiedBrickUi
  , captureDiagnosticExcerptsWithDirs
  ) where

import Brick.AttrMap (AttrMap, AttrName, attrMap, attrName)
import Brick.BChan (BChan)
import Brick.Main (App (..), customMain, halt, neverShowCursor, suspendAndResume)
import Brick.Types (BrickEvent (..), EventM, ViewportType (Vertical), Widget, get, put)
import Brick.Widgets.Border (borderAttr, hBorder, vBorder)
import Brick.Widgets.Core
  ( Padding (Max)
  , hBox
  , hLimitPercent
  , padRight
  , txt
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
import Buildr.Theme
  ( ColorDepth (..)
  , RgbColor (..)
  , SemanticRole (..)
  , Theme (themeBackground, themeName)
  , allSemanticRoles
  , rgbTo256Index
  , roleLabel
  , themeColorOf
  )
import Buildr.Utf8 (readUtf8File)
import Buildr.View.Render
  ( StyledLine
  , StyledViewFrame (..)
  , renderUnifiedStyledFrame
  , wrapStyledLine
  )
import Buildr.View.State
  ( ActivePane (..)
  , FocusNode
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
import Data.Word (Word8)
import Graphics.Vty
  ( Color (Color240, ISOColor, RGBColor)
  , Event (..)
  , Key (..)
  , Modifier (..)
  , bold
  , defAttr
  , standout
  , withBackColor
  , withForeColor
  , withStyle
  )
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

roleAttr :: SemanticRole -> AttrName
roleAttr = attrName . T.unpack . roleLabel

inspRoleAttr :: SemanticRole -> AttrName
inspRoleAttr r = attrName ("insp." <> T.unpack (roleLabel r))

focusRoleAttr :: SemanticRole -> AttrName
focusRoleAttr r = attrName ("focus." <> T.unpack (roleLabel r))

leafFocusRoleAttr :: SemanticRole -> AttrName
leafFocusRoleAttr r = attrName ("leaf." <> T.unpack (roleLabel r))

inspBgAttrName :: AttrName
inspBgAttrName = attrName "insp.bg"

focusBgAttrName :: AttrName
focusBgAttrName = attrName "focus.bg"

leafFocusBgAttrName :: AttrName
leafFocusBgAttrName = attrName "leaf.bg"

focusedAttrName :: AttrName
focusedAttrName = attrName "focused"

-- | Maps a 'SemanticRole' colour onto a @vty@ 'Color' for the negotiated 'ColorDepth'.
-- Uses xterm's @Color240 (n - 16)@ offset for palette indices @>= 16@.
toVtyColor :: ColorDepth -> SemanticRole -> RgbColor -> Maybe Color
toVtyColor depth role rgb@(RgbColor r g b) = case depth of
  DepthMonochrome -> Nothing
  DepthTrueColor24 -> Just (RGBColor (clampW8 r) (clampW8 g) (clampW8 b))
  DepthPalette256 ->
    let idx = rgbTo256Index rgb
     in Just $
          if idx < 16
            then ISOColor (fromIntegral idx)
            else Color240 (fromIntegral (min 239 (idx - 16)))
  DepthAnsi16 -> Just (ISOColor (roleAnsi16Index role))
 where
  clampW8 = fromIntegral . max 0 . min 255

-- | Maps each semantic role to a standard 16-colour ANSI index (0..15).
roleAnsi16Index :: SemanticRole -> Word8
roleAnsi16Index = \case
  RoleStateDone -> 10
  RoleStateDoneDim -> 2
  RoleStateCompiling -> 14
  RoleStateOverrun -> 11
  RoleStateWaiting -> 8
  RoleStateSkipped -> 7
  RoleStateFailed -> 9
  RoleStateBlocked -> 5
  RoleStateNotReached -> 8
  RolePhaseParse -> 12
  RolePhaseTypecheck -> 13
  RolePhaseSimplify -> 14
  RolePhaseCodegen -> 10
  RolePhaseOther -> 7
  RoleDiagError -> 9
  RoleDiagWarning -> 11
  RoleDiagAdvice -> 12
  RoleDiagLabelPrimary -> 9
  RoleDiagLabelSecondary -> 12
  RoleDiagCode -> 8
  RoleDiagFlag -> 14
  RoleDiagHelp -> 10
  RoleDiagLink -> 12
  RoleDiagGutter -> 8
  RoleDiagFrame -> 8
  RoleDiagFilename -> 15
  RoleChromeText -> 7
  RoleChromeTextStrong -> 15
  RoleChromeMuted -> 8
  RoleChromeMutedStrong -> 7
  RoleChromeAccent -> 12
  RoleChromeBackground -> 8
  RoleChromeSurface -> 8
  RoleChromeRaised -> 8
  RoleChromeMark -> 11
  RoleSynType -> 13
  RoleSynFunction -> 12
  RoleSynString -> 10
  RoleSynNumber -> 13
  RoleSynOperator -> 7
  RoleSynComment -> 8

-- | Builds the @brick@ 'AttrMap' from a 'Theme' and negotiated 'ColorDepth'.
-- Monochrome mode and the @plain@ theme preserve bold/standout hierarchy with
-- zero colour escapes.
buildThemeAttrMap :: Theme -> ColorDepth -> AttrMap
buildThemeAttrMap theme depth
  | themeName theme == "plain" || depth == DepthMonochrome =
      attrMap
        defAttr
        [ (roleAttr RoleChromeTextStrong, withStyle defAttr bold)
        , (inspRoleAttr RoleChromeTextStrong, withStyle defAttr bold)
        , (focusedAttrName, withStyle defAttr standout)
        , (focusBgAttrName, withStyle defAttr standout)
        , (leafFocusBgAttrName, withStyle (withStyle defAttr standout) bold)
        ]
  | otherwise =
      let hasBg = depth == DepthTrueColor24 || depth == DepthPalette256
          bgCol = if hasBg then toVtyColor depth RoleChromeBackground (themeBackground theme) else Nothing
          surfCol = if hasBg then toVtyColor depth RoleChromeSurface (themeColorOf theme RoleChromeSurface) else Nothing
          raisedCol = if hasBg then toVtyColor depth RoleChromeRaised (themeColorOf theme RoleChromeRaised) else Nothing
          leafBgCol =
            if hasBg
              then
                let RgbColor br bg bb = themeColorOf theme RoleChromeRaised
                    RgbColor ar ag ab = themeColorOf theme RoleDiagAdvice
                    mix x y = max 0 (min 255 ((x * 3 + y) `div` 4))
                 in toVtyColor depth RoleChromeRaised (RgbColor (mix br ar) (mix bg ag) (mix bb ab))
              else Nothing
          fgBase = toVtyColor depth RoleChromeText (themeColorOf theme RoleChromeText)
          baseAttr = applyBg bgCol (applyFg fgBase defAttr)
          inspBaseAttr = applyBg surfCol (applyFg fgBase defAttr)
          focusBaseAttr =
            if hasBg
              then applyBg raisedCol (applyFg fgBase defAttr)
              else withStyle baseAttr standout
          leafBaseAttr =
            if hasBg
              then applyBg leafBgCol (applyFg fgBase defAttr)
              else withStyle (withStyle baseAttr standout) bold
          roleEntry attrFn bAttr role =
            let fg = toVtyColor depth role (themeColorOf theme role)
                a0 = applyFg fg bAttr
                a1 = if role == RoleChromeTextStrong || role == RoleSynFunction then withStyle a0 bold else a0
             in (attrFn role, a1)
          focusEntry role =
            if hasBg
              then
                let fg = toVtyColor depth role (themeColorOf theme role)
                    a0 = applyFg fg focusBaseAttr
                    a1 = if role == RoleChromeTextStrong || role == RoleSynFunction then withStyle a0 bold else a0
                 in (focusRoleAttr role, a1)
              else (focusRoleAttr role, focusBaseAttr)
          leafEntry role =
            if hasBg
              then
                let fg = toVtyColor depth role (themeColorOf theme role)
                    a0 = applyFg fg leafBaseAttr
                    a1 = if role == RoleChromeTextStrong || role == RoleSynFunction then withStyle a0 bold else a0
                 in (leafFocusRoleAttr role, a1)
              else (leafFocusRoleAttr role, leafBaseAttr)
          borderCol = toVtyColor depth RoleDiagFrame (themeColorOf theme RoleDiagFrame)
          borderA = applyFg borderCol baseAttr
       in attrMap
            baseAttr
            ( (focusedAttrName, focusBaseAttr)
                : (focusBgAttrName, focusBaseAttr)
                : (leafFocusBgAttrName, leafBaseAttr)
                : (inspBgAttrName, inspBaseAttr)
                : (borderAttr, borderA)
                : map (roleEntry roleAttr baseAttr) allSemanticRoles
                ++ map (roleEntry inspRoleAttr inspBaseAttr) allSemanticRoles
                ++ map focusEntry allSemanticRoles
                ++ map leafEntry allSemanticRoles
            )
 where
  applyFg Nothing a = a
  applyFg (Just c) a = withForeColor a c
  applyBg Nothing a = a
  applyBg (Just c) a = withBackColor a c

-- | Runs the unified @brick@/@vty@ UI until the user presses @q@ (or @Ctrl-C@).
-- On 'TeBuildFinished', updates to the final report and remains open so the
-- user can inspect errors, phases, critical path, and source excerpts.
runUnifiedBrickUi :: Theme -> ColorDepth -> BChan TermEvent -> Int -> Int -> BuildReport -> IO ViewState
runUnifiedBrickUi theme depth chan initCols initRows initRep = do
  let initView = syncRowOrder initRep (initialViewState initCols initRows)
      initState = TermState{tsReport = initRep, tsView = initView}
      aMap = buildThemeAttrMap theme depth
      app =
        App
          { appDraw = drawApp
          , appChooseCursor = neverShowCursor
          , appHandleEvent = handleAppEvent
          , appStartEvent = pure ()
          , appAttrMap = const aMap
          }
      vtyBuilder = mkVty defaultConfig
  finalState <- customMain (Just vtyBuilder) (Just chan) app initState
  pure (tsView finalState)

drawApp :: TermState -> [Widget TermName]
drawApp st =
  let frame = renderUnifiedStyledFrame (tsReport st) (tsView st)
      cols = max 1 (vsCols (tsView st))
      leftPct = 48
      treeActive = vsActivePane (tsView st) == PaneTree
      inspCols =
        if svfSideBySide frame
          then max 10 (cols - ((cols * leftPct) `div` 100) - 1)
          else cols
      headerW = vBox (map drawStyledLine (svfHeader frame))
      treeRows = map (drawTreeRow treeActive) (svfTree frame)
      treeW =
        if null treeRows
          then withAttr (roleAttr RoleChromeMuted) (txt "No modules discovered yet.")
          else viewport RnTree Vertical (vBox treeRows)
      inspRows =
        concatMap
          ( \(ln, isHi, isLeaf) ->
              map (\wl -> (wl, isHi, isLeaf)) (wrapStyledLine inspCols ln)
          )
          (svfInspectorRows frame)
      inspW =
        withAttr inspBgAttrName $
          viewport RnInspector Vertical (vBox (map drawInspectorRow inspRows))
      bodyW
        | svfSideBySide frame =
            hBox [hLimitPercent leftPct treeW, vBorder, inspW]
        | vsInspectorOpen (tsView st) =
            inspW
        | otherwise =
            treeW
      footerW = padRight Max (drawStyledLine (svfFooter frame))
   in [vBox [headerW, hBorder, bodyW, hBorder, footerW]]

drawStyledLineWith :: (SemanticRole -> AttrName) -> StyledLine -> Widget TermName
drawStyledLineWith _ [] = txt " "
drawStyledLineWith attrFn chunks = hBox [withAttr (attrFn r) (txt t) | (r, t) <- chunks]

drawStyledLine :: StyledLine -> Widget TermName
drawStyledLine = drawStyledLineWith roleAttr

drawInspectorRow :: (StyledLine, Bool, Bool) -> Widget TermName
drawInspectorRow (chunks, isHi, isLeaf)
  | isHi && isLeaf =
      visible
        $ withAttr leafFocusBgAttrName
        $ padRight Max
        $ hBox [withAttr (leafFocusRoleAttr RoleDiagAdvice) (txt "▪ "), drawStyledLineWith leafFocusRoleAttr chunks]
  | isHi =
      visible
        $ withAttr focusBgAttrName
        $ padRight Max
        $ hBox [withAttr (focusRoleAttr RoleChromeMark) (txt "▎ "), drawStyledLineWith focusRoleAttr chunks]
  | otherwise =
      withAttr inspBgAttrName (padRight Max (hBox [txt "  ", drawStyledLineWith inspRoleAttr chunks]))

drawTreeRow :: Bool -> (FocusNode, StyledLine, Bool) -> Widget TermName
drawTreeRow treeActive (_node, chunks, isFocused)
  | isFocused && treeActive =
      visible
        $ withAttr focusBgAttrName
        $ padRight Max
        $ hBox [withAttr (focusRoleAttr RoleChromeMark) (txt "▎"), drawStyledLineWith focusRoleAttr chunks]
  | isFocused =
      padRight Max (hBox [withAttr (roleAttr RoleChromeMuted) (txt "│"), drawStyledLine chunks])
  | otherwise =
      padRight Max (hBox [txt " ", drawStyledLine chunks])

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
      KChar '\t' -> Just VaSwitchPane
      KChar ' ' -> Just VaToggleExpand
      KChar 'q' -> Just VaQuit
      KChar 'e' -> Just VaOpenEditor
      KChar 'n' -> Just VaNextError
      KChar 'g' -> Just VaGraph
      KChar 'c' -> Just VaCriticalPath
      KChar 'd' -> Just VaDiagnostics
      KChar 'h' -> Just VaHistory
      KChar '/' -> Just VaSearchStart
      KChar 'f' -> Just VaToggleFailedOnly
      KChar 't' -> Just VaToggleWarnings
      _ -> Nothing

-- | Captures bounded source excerpts from disk for diagnostics whose files exist,
-- resolving relative paths against the owning unit's package directory from
-- @plan.json@ (or a unique match across known local package directories when the
-- unit is unknown). Any read error is captured in 'seError' instead of being
-- silently ignored.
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
