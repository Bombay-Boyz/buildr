-- |
-- Module      : Buildr.Cli.Replay
-- Description : Terminal loop for time-aware @buildr replay@.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Drives the pure "Buildr.Replay" state machine: a 50 ms tick advances trace
-- time, keys map to 'ReplayCmd's, and every tick repaints in place with
-- 'paintFrame' (the same renderer as a live build). Stops at the end of the
-- trace unless the user paused or stepped, in which case it waits for @q@.
module Buildr.Cli.Replay
  ( runTimedReplay
  ) where

import Buildr.Caps
  ( TerminalCaps (tcGlyphSet)
  , TerminalDimensions (tdCols, tdRows)
  , effectiveViewMode
  )
import Buildr.Cli.Tui (KeyEvent (..), readKeyNonBlocking)
import Buildr.Event (Event)
import Buildr.Grammar (ViewMode, asciiFor)
import Buildr.Replay
  ( ReplayCmd (CmdQuit)
  , ReplayState (rsModel, rsPaused)
  , advanceReplay
  , applyReplayCmd
  , newReplay
  , replayAtEnd
  , replayKey
  , replayStatusLine
  )
import Buildr.Signal (withTerminalRestored)
import Buildr.Terminal (getTerminalDimensions, paintFrame)
import Buildr.Theme (Theme)
import Buildr.View (renderViewWithDimsAndCaps)
import Control.Concurrent (threadDelay)
import Data.Int (Int64)
import Data.Text qualified as T (isInfixOf, lines, unlines)
import Data.Text.IO qualified as TIO (putStr)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hFlush, stdout)

-- | Plays @events@ in the terminal. Returns when the user quits, or at the end
-- of the trace if playback was never paused.
runTimedReplay :: TerminalCaps -> Theme -> ViewMode -> Double -> Bool -> [Event] -> IO ()
runTimedReplay caps theme viewMode speed startPaused events =
  withTerminalRestored True $ do
    t0 <- getMonotonicTimeNSec
    loop (newReplay speed startPaused events) startPaused 0 t0
 where
  loop st everPaused prevLines lastNs = do
    dims <- getTerminalDimensions
    let mode = effectiveViewMode viewMode dims
        body = renderViewWithDimsAndCaps caps theme dims mode Nothing (rsModel st)
        -- The live view's own key hints (view switching, detach) do not
        -- apply during replay; the status line lists the replay keys.
        body' = T.unlines (filter (not . T.isInfixOf "[Keys:") (T.lines body))
        frame = asciiFor (tcGlyphSet caps) (body' <> replayStatusLine st)
        (bytes, n) = paintFrame prevLines (tdRows dims) (tdCols dims) frame
    TIO.putStr bytes >> hFlush stdout
    if replayAtEnd st && not everPaused
      then putStr "\r\n"
      else do
        threadDelay 50000
        key <- readKeyNonBlocking
        now <- getMonotonicTimeNSec
        let cmd = case key of
              Just (KeyChar c) -> replayKey c
              _ -> Nothing
            elapsed = fromIntegral (now - lastNs) :: Int64
        case cmd of
          Just CmdQuit -> putStr "\r\n"
          Just c ->
            let st' = applyReplayCmd c st
             in loop st' (everPaused || rsPaused st') n now
          Nothing -> loop (advanceReplay elapsed st) everPaused n now
