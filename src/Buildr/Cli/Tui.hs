-- |
-- Module      : Buildr.Cli.Tui
-- Description : Interactive TUI state, keys and live render loop.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- TUI state machine (§12.6), raw key reading, the interactive input loop and
-- the in-place live frame renderer (audit R-01).
--
-- Split out of "Buildr.Cli" by responsibility (audit R-10).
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
    ( effectiveViewMode,
      formatOsc9Progress,
      renderMinIntervalNs,
      TaskbarState(TaskbarNormal, TaskbarError),
      TerminalCaps(tcGlyphSet),
      TerminalDimensions(tdRows, tdCols) )
import Buildr.Cli.Toolchain ( toolVersion )
import Buildr.Estimate ( estimateRemaining, renderEstimate )
import Buildr.Event
    ( DiagnosticPayload(diagSpan, diagMessage, diagHints),
      ModuleName,
      SourceSpan(spanStartLine, spanFile),
      spanKnown,
      UnitId )
import Buildr.Grammar
    ( asciiFor, ViewMode(ViewGraph, ViewMosaic, ViewZen) )
import Buildr.Hinsight
    ( applyHoleFitToFile,
      checkHinsightGate,
      formatExplanation,
      parseHoleFits,
      requestExplanation,
      HoleFit(hfExpr, hfIndex) )
import Buildr.Model
    ( bmCompleted, countModulesByStatus, BuildModel(bmDiagnostics) )
import Buildr.Terminal
    ( paintFrame, truncateToCols, getTerminalDimensions )
import Buildr.Theme ( Theme )
import Buildr.View ( renderViewWithDimsAndCaps )
import Control.Concurrent ( threadDelay )
import Control.Concurrent.MVar
    ( MVar,
      modifyMVar_,
      newEmptyMVar,
      newMVar,
      readMVar,
      takeMVar,
      tryPutMVar )
import Control.Monad ( when, forever, unless, void )
import Data.IORef ( newIORef, readIORef, writeIORef )
import Data.Int ( Int64 )
import Data.Maybe ( fromMaybe )
import Data.Text ( Text )
import Data.Word ( Word64 )
import GHC.Clock ( getMonotonicTimeNSec )
import System.Environment ( lookupEnv )
import System.IO ( Handle, stdout, stdin, hFlush, hReady )
import System.Process ( createProcess, proc )
import System.Timeout ( timeout )
import qualified Data.ByteString.Char8 as BSC8 ()
import qualified Data.Map.Strict as Map ( elems, findWithDefault )
import qualified Data.Text as T
    ( pack, intercalate, isSuffixOf, null, unpack )
import qualified Data.Text.IO as TIO ( hPutStr, putStr, putStrLn )

-- | TUI state managed by background renderer and interactive input thread.
data TuiState = TuiState
  { tsViewMode     :: !ViewMode
  , tsShowWarnings :: !Bool
  , tsShowRawGhc   :: !Bool
  , tsSelectedRow  :: !Int
  , tsDetached     :: !Bool
  , tsDimensions   :: !TerminalDimensions
  } deriving (Eq, Show)

-- | Default initial state for the interactive TUI.
defaultTuiState :: TerminalDimensions -> ViewMode -> TuiState
defaultTuiState dims mode = TuiState
  { tsViewMode     = mode
  , tsShowWarnings = True
  , tsShowRawGhc   = False
  , tsSelectedRow  = 0
  , tsDetached     = False
  , tsDimensions   = dims
  }

-- | Keyboard event parsed from raw terminal input.
data KeyEvent
  = KeyUp
  | KeyDown
  | KeyEnter
  | KeyChar !Char
  | KeyOther
  deriving (Eq, Show)

-- | Pure state transition for interactive key events (§12.6).
handleTuiKey :: KeyEvent -> TuiState -> TuiState
handleTuiKey ev s = case ev of
  KeyChar 'g' -> s { tsViewMode = ViewGraph }
  KeyChar 'm' -> s { tsViewMode = ViewMosaic }
  KeyChar 'z' -> s { tsViewMode = ViewZen }
  KeyChar 't' -> s { tsShowWarnings = not (tsShowWarnings s) }
  KeyChar 'r' -> s { tsShowRawGhc = not (tsShowRawGhc s) }
  KeyUp       -> s { tsSelectedRow = max 0 (tsSelectedRow s - 1) }
  KeyDown     -> s { tsSelectedRow = tsSelectedRow s + 1 }
  KeyChar 'q' -> s { tsDetached = True }
  _           -> s

-- | Non-blocking key event reader.
readKeyNonBlocking :: IO (Maybe KeyEvent)
readKeyNonBlocking = do
  ready <- hReady stdin
  if not ready
    then pure Nothing
    else do
      c <- getChar
      if c == '\n' || c == '\r'
        then pure (Just KeyEnter)
        else if c == '\ESC'
          then do
            r2 <- hReady stdin
            if not r2
              then pure (Just (KeyChar '\ESC'))
              else do
                c2 <- getChar
                if c2 == '['
                  then do
                    r3 <- hReady stdin
                    if not r3
                      then pure (Just KeyOther)
                      else do
                        c3 <- getChar
                        case c3 of
                          'A' -> pure (Just KeyUp)
                          'B' -> pure (Just KeyDown)
                          _   -> pure (Just KeyOther)
                  else pure (Just KeyOther)
          else pure (Just (KeyChar c))

-- | Interactive keyboard control loop for TTY sessions (§12.6, §14, §15).
interactiveInputLoop :: MVar TuiState -> MVar BuildModel -> IO ()
interactiveInputLoop tuiVar modelVar = forever $ do
  threadDelay 50000
  mKey <- readKeyNonBlocking
  case mKey of
    Nothing -> pure ()
    Just key -> handleKey key
  where
    handleKey = \case
      KeyChar 'q' -> do
        modifyMVar_ tuiVar (\s -> pure (handleTuiKey (KeyChar 'q') s))
        putStr "\nbuildr: detached display. Compilation continuing in background...\n"
        hFlush stdout
      KeyUp       -> modifyMVar_ tuiVar (\s -> pure (handleTuiKey KeyUp s))
      KeyDown     -> modifyMVar_ tuiVar (\s -> pure (handleTuiKey KeyDown s))
      KeyChar 'g' -> modifyMVar_ tuiVar (\s -> pure (handleTuiKey (KeyChar 'g') s))
      KeyChar 'm' -> modifyMVar_ tuiVar (\s -> pure (handleTuiKey (KeyChar 'm') s))
      KeyChar 'z' -> modifyMVar_ tuiVar (\s -> pure (handleTuiKey (KeyChar 'z') s))
      KeyChar 't' -> modifyMVar_ tuiVar (\s -> pure (handleTuiKey (KeyChar 't') s))
      KeyChar 'r' -> do
        modifyMVar_ tuiVar (\s -> pure (handleTuiKey (KeyChar 'r') s))
        s <- readMVar tuiVar
        let msg = if tsShowRawGhc s
                    then "\nbuildr: raw compiler messages enabled (press 'r' to return to Tadka formatting)\n"
                    else "\nbuildr: formatted Tadka diagnostics restored\n"
        putStr msg
        hFlush stdout
      KeyEnter    -> do
        s <- readMVar tuiVar
        m <- readMVar modelVar
        case bmDiagnostics m of
          (d:_) -> do
            putStrLn ("\n--- Diagnostic for selected module [" <> show (tsSelectedRow s) <> "] ---")
            TIO.putStrLn (T.intercalate "\n" (diagMessage d))
            hFlush stdout
          [] -> pure ()
      KeyChar 'x' -> do
        m <- readMVar modelVar
        case bmDiagnostics m of
          (d:_) -> do
            putStrLn "\n--- On-Demand Error Explanation (§14, §15) ---"
            gate <- toolVersion "ghc" >>= checkHinsightGate
            res <- requestExplanation gate d
            case res of
              Left err   -> TIO.putStrLn ("  " <> err)
              Right expl -> TIO.putStr (formatExplanation expl)
            hFlush stdout
          [] -> do
            putStrLn "\nbuildr: no compiler errors or typed holes to explain."
            hFlush stdout
      KeyChar c | c >= '1' && c <= '9' -> do
        let idx = fromEnum c - fromEnum '0'
        m <- readMVar modelVar
        case bmDiagnostics m of
          (d:_) -> do
            let fits = parseHoleFits (diagMessage d <> diagHints d)
                matchingFit = [ f | f <- fits, hfIndex f == idx ]
            case matchingFit of
              (_:_) | not (spanKnown (diagSpan d)) ->
                putStrLn "\nbuildr: this diagnostic has no source location; nothing to apply" >> hFlush stdout
              (fit:_) -> do
                applyRes <- applyHoleFitToFile (spanFile (diagSpan d)) (diagSpan d) fit
                case applyRes of
                  Right () -> do
                    putStrLn ("\nbuildr: applied typed-hole suggestion [" <> show idx <> "] "
                               <> T.unpack (hfExpr fit) <> " to " <> spanFile (diagSpan d))
                    hFlush stdout
                  Left err -> do
                    putStrLn ("\nbuildr: failed to apply typed-hole suggestion: " <> T.unpack err)
                    hFlush stdout
              [] -> pure ()
          [] -> pure ()
      KeyChar 'e' -> do
        m <- readMVar modelVar
        let diags = bmDiagnostics m
        case diags of
          (d:_) | not (spanKnown (diagSpan d)) ->
            putStrLn "\nbuildr: the first diagnostic has no source location to open" >> hFlush stdout
          (d:_) -> do
            let sp = diagSpan d
                file = spanFile sp
                line = spanStartLine sp
            mEd <- lookupEnv "EDITOR"
            let editor = fromMaybe "nano" mEd
            _ <- createProcess (proc editor ["+" <> show line, file])
            pure ()
          [] -> pure ()
      _ -> pure ()

-- | Owner of the in-place live frame: the target human output handle, how
-- many lines are painted now, and the "something changed" signal for the
-- renderer. Every write to the terminal during a live build goes through it,
-- so permanent output (diagnostics) is printed /above/ the frame instead of
-- being painted over, and the frame can be erased before the summary (VIS-5,
-- Rule 7; audit F-01).
data LiveConsole = LiveConsole !Handle !(MVar Int) !(MVar ())

newLiveConsole :: Handle -> IO LiveConsole
newLiveConsole h = LiveConsole h <$> newMVar 0 <*> newEmptyMVar

-- | Wakes the renderer: the model changed. Never blocks.
consoleNotify :: LiveConsole -> IO ()
consoleNotify (LiveConsole _ _ dirty) = void (tryPutMVar dirty ())

eraseFrame :: Int -> Text
eraseFrame n
  | n <= 0    = ""
  | n == 1    = "\r\ESC[J"
  | otherwise = "\r\ESC[" <> T.pack (show (n - 1)) <> "A\ESC[J"

-- | Erases the frame, prints @txt@ permanently, and leaves the frame to be
-- repainted below it on the next tick.
consolePrintAbove :: LiveConsole -> Text -> IO ()
consolePrintAbove (LiveConsole h v _) txt = modifyMVar_ v $ \n -> do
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
  modifyMVar_ tuiVar (\s -> pure s { tsDimensions = dims })
  tState <- readMVar tuiVar
  unless (tsDetached tState) $ do
    m <- readMVar modelVar
    let effMode = effectiveViewMode (tsViewMode tState) dims
        mSel = if effMode == ViewGraph then Just (tsSelectedRow tState) else Nothing
        -- the estimate line lives outside the pure view (it needs history),
        -- so the view is given one row less to keep the frame in the window
        estLine = if bmCompleted m then Nothing else renderEstimate (estimateRemaining usual m)
        viewDims = maybe dims (const dims { tdRows = tdRows dims - 1 }) estLine
        body = renderViewWithDimsAndCaps caps theme viewDims effMode mSel m
        frame = asciiFor (tcGlyphSet caps) $ body <> (if T.null body || "\n" `T.isSuffixOf` body then "" else "\n")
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
