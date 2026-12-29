-- |
-- Module      : Buildr.Cli.Tui
-- Description : Interactive TUI state, keys and live render loop.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- TUI state machine, raw key reading, the interactive input loop and
-- the in-place live frame renderer.
--
-- Split out of "Buildr.Cli" by responsibility.
module Buildr.Cli.Tui
  ( TuiState (..)
  , defaultTuiState
  , KeyEvent (..)
  , handleTuiKey
  , readKeyNonBlocking
  , interactiveInputLoop
  , liveRenderLoop
  , LiveConsole
  , newLiveConsole
  , consolePrintAbove
  , consoleClear
  , consoleNotify
  ) where

import Buildr.Caps
  ( TaskbarState (TaskbarError, TaskbarNormal)
  , TerminalCaps (tcColorDepth, tcGlyphSet)
  , TerminalDimensions (tdCols, tdRows)
  , effectiveViewMode
  , formatOsc9Progress
  , renderMinIntervalNs
  )
import Buildr.Cli.Toolchain (toolVersion)
import Buildr.Dashboard (DashboardOptions (doHistoryLoaded), defaultDashboardOptions, renderDashboard)
import Buildr.Estimate (estimateRemaining, renderEstimate)
import Buildr.Event
  ( DiagnosticPayload (diagHints, diagMessage, diagSeverity, diagSpan)
  , DiagnosticSeverity (SeverityWarning)
  , ModuleName
  , SourceSpan (spanFile, spanStartLine)
  , UnitId
  , spanKnown
  )
import Buildr.Exception (tryIO)
import Buildr.Grammar
  ( ViewMode (ViewDashboard, ViewGraph, ViewMosaic, ViewZen)
  , asciiFor
  )
import Buildr.Hinsight
  ( HoleFit (hfExpr, hfIndex)
  , applyHoleFitToFile
  , checkHinsightGate
  , formatExplanation
  , parseHoleFits
  , requestExplanation
  )
import Buildr.Model
  ( BuildModel (bmDiagnostics, bmUnits)
  , ModuleInfo (miName)
  , UnitInfo (uiId, uiModules)
  , bmCompleted
  , bmFinality
  , countModulesByStatus
  )
import Buildr.Terminal
  ( getTerminalDimensions
  , paintFrame
  , truncateToCols
  )
import Buildr.Terminal.Sanitize (SafeText, SanitizePolicy (SgrOnly, StripAll), sanitize, unSafeText)
import Buildr.Theme (ColorDepth (DepthMonochrome), Theme)
import Buildr.View (renderGraphViewWithHistory, renderViewWithDimsAndCaps)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar_
  , newEmptyMVar
  , newMVar
  , readMVar
  , takeMVar
  , tryPutMVar
  )
import Control.Monad (forM_, forever, unless, void, when)
import Data.ByteString.Char8 qualified as BSC8 ()
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map (elems, findWithDefault, fromList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
  ( intercalate
  , isSuffixOf
  , null
  , pack
  )
import Data.Text.IO qualified as TIO (hPutStr)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (lookupEnv)
import System.IO (Handle, hFlush, hReady, isEOF, stdin)
import System.Timeout (timeout)

-- | TUI state managed by background renderer and interactive input thread.
data TuiState = TuiState
  { tsViewMode :: !ViewMode
  , tsShowWarnings :: !Bool
  , tsShowRawGhc :: !Bool
  , tsSelectedRow :: !Int
  , tsDetached :: !Bool
  , tsDimensions :: !TerminalDimensions
  }
  deriving stock (Eq, Show)

-- | Default initial state for the interactive TUI.
defaultTuiState :: TerminalDimensions -> ViewMode -> TuiState
defaultTuiState dims mode =
  TuiState
    { tsViewMode = mode
    , tsShowWarnings = True
    , tsShowRawGhc = False
    , tsSelectedRow = 0
    , tsDetached = False
    , tsDimensions = dims
    }

-- | Keyboard event parsed from raw terminal input.
data KeyEvent
  = KeyUp
  | KeyDown
  | KeyEnter
  | KeyChar !Char
  | KeyOther
  deriving stock (Eq, Show)

-- | Pure state transition for interactive key events.
handleTuiKey :: KeyEvent -> TuiState -> TuiState
handleTuiKey ev s = case ev of
  KeyChar 'g' -> s{tsViewMode = ViewGraph}
  KeyChar 'd' -> s{tsViewMode = ViewDashboard}
  KeyChar 'm' -> s{tsViewMode = ViewMosaic}
  KeyChar 'z' -> s{tsViewMode = ViewZen}
  KeyChar 't' -> s{tsShowWarnings = not (tsShowWarnings s)}
  KeyChar 'r' -> s{tsShowRawGhc = not (tsShowRawGhc s)}
  KeyUp -> s{tsSelectedRow = max 0 (tsSelectedRow s - 1)}
  KeyDown -> s{tsSelectedRow = tsSelectedRow s + 1}
  KeyChar 'q' -> s{tsDetached = True}
  _ -> s

-- | Non-blocking key event reader.
-- Handles EOF cleanly without crashing, and drains complete CSI/SS3 escape
-- sequences so trailing parameter digits never leak as keypresses (R-H05).
readKeyNonBlocking :: IO (Maybe KeyEvent)
readKeyNonBlocking = do
  eReady <- tryIO (hReady stdin)
  case eReady of
    Left _ -> pure Nothing
    Right False -> pure Nothing
    Right True -> do
      eEof <- tryIO isEOF
      case eEof of
        Right False -> do
          eChar <- tryIO getChar
          case eChar of
            Left _ -> pure Nothing
            Right '\n' -> pure (Just KeyEnter)
            Right '\r' -> pure (Just KeyEnter)
            Right '\ESC' -> readEscSequence
            Right c -> pure (Just (KeyChar c))
        _ -> pure Nothing
 where
  readEscSequence = do
    r2 <- tryIO (hReady stdin)
    case r2 of
      Right True -> do
        ec2 <- tryIO getChar
        case ec2 of
          Right '[' -> readCsi []
          Right 'O' -> do
            r3 <- tryIO (hReady stdin)
            case r3 of
              Right True -> do
                ec3 <- tryIO getChar
                pure $ case ec3 of
                  Right 'A' -> Just KeyUp
                  Right 'B' -> Just KeyDown
                  _ -> Just KeyOther
              _ -> pure (Just KeyOther)
          Right _ -> pure (Just KeyOther)
          Left _ -> pure (Just (KeyChar '\ESC'))
      _ -> pure (Just (KeyChar '\ESC'))
  readCsi acc = do
    r <- tryIO (hReady stdin)
    case r of
      Right True -> do
        ec <- tryIO getChar
        case ec of
          Right ch
            | ch >= '@' && ch <= '~' ->
                pure $ case (reverse acc, ch) of
                  ([], 'A') -> Just KeyUp
                  ([], 'B') -> Just KeyDown
                  _ -> Just KeyOther
            | length acc >= 16 -> pure (Just KeyOther)
            | otherwise -> readCsi (ch : acc)
          Left _ -> pure (Just KeyOther)
      _ -> pure (Just KeyOther)

-- | Interactive keyboard control loop for TTY sessions.
-- Routes all output through 'LiveConsole' so the live frame is never corrupted,
-- and resolves Enter/x/e/1-9 against the selected diagnostic (respecting 'tsShowWarnings').
interactiveInputLoop :: LiveConsole -> TerminalCaps -> MVar TuiState -> MVar BuildModel -> IO ()
interactiveInputLoop console caps tuiVar modelVar = forever $ do
  threadDelay 50000
  mKey <- readKeyNonBlocking
  forM_ mKey handleKey
 where
  sanPol = if tcColorDepth caps == DepthMonochrome then StripAll else SgrOnly
  say txt = consolePrintAbove console (sanitize sanPol (asciiFor (tcGlyphSet caps) txt))
  visibleDiags s m =
    let ds = bmDiagnostics m
     in if tsShowWarnings s then ds else filter ((/= SeverityWarning) . diagSeverity) ds
  selectedDiag s m =
    let ds = visibleDiags s m
        idx = tsSelectedRow s
     in case ds of
          [] -> Nothing
          _ -> case drop (max 0 (min (length ds - 1) idx)) ds of
            (d : _) -> Just d
            [] -> Nothing
  handleKey = \case
    KeyChar 'q' -> do
      modifyMVar_ tuiVar (pure . handleTuiKey (KeyChar 'q'))
      say "buildr: detached display. Compilation continuing in background..."
    KeyUp -> modifyMVar_ tuiVar (pure . handleTuiKey KeyUp)
    KeyDown -> modifyMVar_ tuiVar (pure . handleTuiKey KeyDown)
    KeyChar 'g' -> modifyMVar_ tuiVar (pure . handleTuiKey (KeyChar 'g'))
    KeyChar 'm' -> modifyMVar_ tuiVar (pure . handleTuiKey (KeyChar 'm'))
    KeyChar 'z' -> modifyMVar_ tuiVar (pure . handleTuiKey (KeyChar 'z'))
    KeyChar 't' -> do
      modifyMVar_ tuiVar (pure . handleTuiKey (KeyChar 't'))
      s <- readMVar tuiVar
      say
        ( if tsShowWarnings s
            then "buildr: warnings shown in diagnostic navigation"
            else "buildr: warnings hidden in diagnostic navigation (press 't' to show)"
        )
    KeyChar 'r' -> do
      modifyMVar_ tuiVar (pure . handleTuiKey (KeyChar 'r'))
      s <- readMVar tuiVar
      say
        ( if tsShowRawGhc s
            then "buildr: raw compiler messages enabled (press 'r' to return to Tadka formatting)"
            else "buildr: formatted Tadka diagnostics restored"
        )
    KeyEnter -> do
      s <- readMVar tuiVar
      m <- readMVar modelVar
      case selectedDiag s m of
        Just d ->
          say
            ( "--- Diagnostic ["
                <> T.pack (show (tsSelectedRow s))
                <> "] ---\n"
                <> T.intercalate "\n" (diagMessage d)
            )
        Nothing -> pure ()
    KeyChar 'x' -> do
      s <- readMVar tuiVar
      m <- readMVar modelVar
      case selectedDiag s m of
        Just d -> do
          gate <- toolVersion "ghc" >>= checkHinsightGate
          res <- requestExplanation gate d
          case res of
            Left err -> say ("--- On-Demand Error Explanation ---\n  " <> err)
            Right expl -> say ("--- On-Demand Error Explanation ---\n" <> formatExplanation expl)
        Nothing ->
          say "buildr: no compiler errors or typed holes to explain."
    KeyChar c | c >= '1' && c <= '9' -> do
      let idx = fromEnum c - fromEnum '0'
      s <- readMVar tuiVar
      m <- readMVar modelVar
      case selectedDiag s m of
        Just d -> do
          let fits = parseHoleFits (diagMessage d <> diagHints d)
              matchingFit = [f | f <- fits, hfIndex f == idx]
          case matchingFit of
            (_ : _)
              | not (spanKnown (diagSpan d)) ->
                  say "buildr: this diagnostic has no source location; nothing to apply"
            (fit : _) -> do
              applyRes <- applyHoleFitToFile (spanFile (diagSpan d)) (diagSpan d) fit
              case applyRes of
                Right () ->
                  say
                    ( "buildr: applied typed-hole suggestion ["
                        <> T.pack (show idx)
                        <> "] "
                        <> hfExpr fit
                        <> " to "
                        <> T.pack (spanFile (diagSpan d))
                    )
                Left err ->
                  say ("buildr: failed to apply typed-hole suggestion: " <> err)
            [] -> pure ()
        Nothing -> pure ()
    KeyChar 'e' -> do
      s <- readMVar tuiVar
      m <- readMVar modelVar
      case selectedDiag s m of
        Just d
          | not (spanKnown (diagSpan d)) ->
              say "buildr: selected diagnostic has no source location to open"
        Just d -> do
          let sp = diagSpan d
          mEd <- lookupEnv "EDITOR"
          let editor = T.pack (fromMaybe "nano" mEd)
          -- Print command via LiveConsole instead of spawning a raw editor
          -- competing with buildr's stdin/stdout.
          say ("buildr: open in editor: " <> editor <> " +" <> T.pack (show (spanStartLine sp)) <> " " <> T.pack (spanFile sp))
        Nothing -> pure ()
    _ -> pure ()

-- | Owner of the in-place live frame: the target human output handle, how
-- many lines are painted now, and the "something changed" signal for the
-- renderer. Every write to the terminal during a live build goes through it,
-- so permanent output (diagnostics) is printed /above/ the frame instead of
-- being painted over, and the frame can be erased before the summary (VIS-5,
-- Rule 7).
data LiveConsole = LiveConsole !Handle !(MVar Int) !(MVar ())

newLiveConsole :: Handle -> IO LiveConsole
newLiveConsole h = LiveConsole h <$> newMVar 0 <*> newEmptyMVar

-- | Wakes the renderer: the model changed. Never blocks.
consoleNotify :: LiveConsole -> IO ()
consoleNotify (LiveConsole _ _ dirty) = void (tryPutMVar dirty ())

eraseFrame :: Int -> Text
eraseFrame n
  | n <= 0 = ""
  | n == 1 = "\r\ESC[J"
  | otherwise = "\r\ESC[" <> T.pack (show (n - 1)) <> "A\ESC[J"

-- | Erases the frame, prints sanitized @txt@ permanently, and leaves the frame
-- to be repainted below it on the next tick. Accepts only 'SafeText' so raw
-- compiler/build output cannot inject terminal escape sequences.
consolePrintAbove :: LiveConsole -> SafeText -> IO ()
consolePrintAbove (LiveConsole h v _) safe = modifyMVar_ v $ \n -> do
  let txt = unSafeText safe
  TIO.hPutStr h (eraseFrame n <> txt <> (if "\n" `T.isSuffixOf` txt then "" else "\n"))
  hFlush h
  pure 0

-- | Erases the live frame entirely (end of build).
consoleClear :: LiveConsole -> IO ()
consoleClear (LiveConsole h v _) = modifyMVar_ v $ \n -> do
  TIO.hPutStr h (eraseFrame n) >> hFlush h
  pure 0

-- | Event-driven live frame (Rule 5, pending C1): a frame is drawn as soon
-- as something changes, but never more than 15 times a second; with no
-- events it still refreshes every 250 ms so elapsed times keep moving.
-- Measured before: fixed 80 ms tick, p95 57 ms event-to-screen, and modules
-- that finished within one tick never appeared at all.
liveRenderLoop :: LiveConsole -> (UnitId -> ModuleName -> Maybe Int64) -> TerminalCaps -> Theme -> MVar BuildModel -> MVar TuiState -> IO ()
liveRenderLoop (LiveConsole h linesVar dirty) usual caps theme modelVar tuiVar = do
  lastRef <- newIORef (0 :: Word64)
  forever $ do
    _ <- timeout 250000 (takeMVar dirty)
    now <- getMonotonicTimeNSec
    lastT <- readIORef lastRef
    let minGapNs = renderMinIntervalNs
        waitNs = if now - lastT < minGapNs then minGapNs - (now - lastT) else 0
    when (waitNs > 0) (threadDelay (fromIntegral (waitNs `div` 1000)))
    getMonotonicTimeNSec >>= writeIORef lastRef
    dims <- getTerminalDimensions
    modifyMVar_ tuiVar (\s -> pure s{tsDimensions = dims})
    tState <- readMVar tuiVar
    unless (tsDetached tState) $ do
      m <- readMVar modelVar
      let effMode = effectiveViewMode (tsViewMode tState) dims
          mSel = if effMode == ViewGraph then Just (tsSelectedRow tState) else Nothing
          -- the estimate line lives outside the pure view (it needs history),
          -- so the view is given one row less to keep the frame in the window
          estLine = if bmCompleted m then Nothing else renderEstimate (estimateRemaining usual m)
          viewDims = maybe dims (const dims{tdRows = tdRows dims - 1}) estLine
          histMap =
            Map.fromList
              [ ((uiId u, miName mi), est)
              | u <- Map.elems (bmUnits m)
              , mi <- Map.elems (uiModules u)
              , Just est <- [usual (uiId u) (miName mi)]
              , est > 0
              ]
          body = case effMode of
            ViewDashboard ->
              asciiFor (tcGlyphSet caps) $
                renderDashboard caps theme viewDims (defaultDashboardOptions{doHistoryLoaded = histMap}) (bmFinality m) m
            ViewGraph ->
              asciiFor (tcGlyphSet caps) $
                renderGraphViewWithHistory caps theme viewDims histMap mSel m
            _ -> renderViewWithDimsAndCaps caps theme viewDims effMode mSel m
          frame =
            asciiFor (tcGlyphSet caps) $
              body
                <> (if T.null body || "\n" `T.isSuffixOf` body then "" else "\n")
                <> maybe "" (\l -> truncateToCols (tdCols dims) ("  " <> l) <> "\n") estLine

          counts = countModulesByStatus m
          doneCount = Map.findWithDefault 0 "done" counts
          failedCount = Map.findWithDefault 0 "failed" counts
          totalMods = sum (Map.elems counts)
          pct = if totalMods > 0 then (doneCount * 100) `div` totalMods else 0
          taskbarSt = if failedCount > 0 then TaskbarError else TaskbarNormal
          osc9 = formatOsc9Progress caps taskbarSt pct

      modifyMVar_ linesVar $ \prevLines -> do
        let (paint, nowLines) = paintFrame prevLines (tdRows dims) (tdCols dims) frame
        unless (T.null osc9) (TIO.hPutStr h osc9)
        TIO.hPutStr h paint
        hFlush h
        pure nowLines
