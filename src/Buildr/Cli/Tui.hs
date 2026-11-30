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
  ) where

import Buildr.Cli.Toolchain ( toolVersion )
import Buildr.Event
    ( DiagnosticPayload(diagSpan, diagMessage, diagHints),
      SourceSpan(spanStartLine, spanFile) )
import Buildr.Grammar ( ViewMode(..) )
import Buildr.Hinsight
    ( applyHoleFitToFile,
      checkHinsightGate,
      formatExplanation,
      parseHoleFits,
      requestExplanation,
      HoleFit(hfExpr, hfIndex) )
import Buildr.Model
    ( countModulesByStatus, BuildModel(bmDiagnostics) )
import Buildr.Terminal
    ( effectiveViewMode,
      formatOsc9Progress,
      getTerminalDimensions,
      paintFrame,
      TaskbarState(TaskbarNormal, TaskbarError),
      TerminalCaps,
      TerminalDimensions(tdCols, tdRows) )
import Buildr.Theme ( Theme )
import Buildr.View ( renderViewWithDimsAndCaps )
import Control.Concurrent
    ( MVar, threadDelay, modifyMVar_, readMVar )
import Control.Monad ( forever, unless )
import Data.IORef ( newIORef, readIORef, writeIORef )
import Data.Maybe ( fromMaybe )
import System.Environment ( lookupEnv )
import System.IO ( stdout, stdin, hFlush, hReady )
import System.Process ( createProcess, proc )
import qualified Data.ByteString.Char8 as BSC8 ()
import qualified Data.Map.Strict as Map ( elems, findWithDefault )
import qualified Data.Text as T ( intercalate, null, unpack )
import qualified Data.Text.IO as TIO ( putStr, putStrLn )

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

-- | Periodically refreshes terminal display with latest model state and dynamic dimensions (§7, §17, §19, §20).
liveRenderLoop :: TerminalCaps -> Theme -> MVar BuildModel -> MVar TuiState -> IO ()
liveRenderLoop caps theme modelVar tuiVar = do
 prevLinesRef <- newIORef (0 :: Int)
 forever $ do
  threadDelay 150000
  dims <- getTerminalDimensions
  modifyMVar_ tuiVar (\s -> pure s { tsDimensions = dims })
  tState <- readMVar tuiVar
  unless (tsDetached tState) $ do
    m <- readMVar modelVar
    let effMode = effectiveViewMode (tsViewMode tState) dims
        mSel = if effMode == ViewGraph then Just (tsSelectedRow tState) else Nothing
        frame = renderViewWithDimsAndCaps caps theme dims effMode mSel m

        counts = countModulesByStatus m
        doneCount = Map.findWithDefault 0 "done" counts
        failedCount = Map.findWithDefault 0 "failed" counts
        totalMods = sum (Map.elems counts)
        pct = if totalMods > 0 then (doneCount * 100) `div` totalMods else 0
        taskbarSt = if failedCount > 0 then TaskbarError else TaskbarNormal
        osc9 = formatOsc9Progress caps taskbarSt pct

    prevLines <- readIORef prevLinesRef
    let (paint, nowLines) = paintFrame prevLines (tdRows dims) (tdCols dims) frame
    unless (T.null osc9) (TIO.putStr osc9)
    TIO.putStr paint
    hFlush stdout
    writeIORef prevLinesRef nowLines
