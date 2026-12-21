-- |
-- Module      : Buildr.Replay
-- Description : Pure, time-aware playback of recorded Event Protocol v1 traces.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- The state machine behind @buildr replay@ (report §12.3, "replay / time
-- travel"). It uses the existing trace format: a list of 'Event's as written
-- by @--record@. All functions are pure; the terminal loop lives in
-- "Buildr.Cli.Replay".
--
-- Timing: an event is due @t_i - t_0@ nanoseconds into the trace, where
-- @t_i@ is its own timestamp and @t_0@ the earliest positive timestamp.
-- @t = 0@ means "not timestamped" (traces recorded before 2026-11-30 wrote
-- plan/graph events that way) and is due immediately. Timestamps from
-- different processes can be slightly out of order, so due times are the
-- running maximum, which keeps playback monotonic without reordering.
module Buildr.Replay
  ( ReplayState (..)
  , ReplayCmd (..)
  , newReplay
  , replayKey
  , applyReplayCmd
  , advanceReplay
  , replayAtEnd
  , replayTotal
  , replayStatusLine
  ) where

import Buildr.Event (Event (..))
import Buildr.Model (BuildModel, applyEvent, foldEvents, initialModel)
import Data.Int (Int64)
import qualified Data.Foldable1 as F1
import qualified Data.List.NonEmpty as NE
import Data.Text (Text)
import qualified Data.Text as T

-- | Playback state. @rsApplied@ events have been folded into @rsModel@.
data ReplayState = ReplayState
  { rsEvents   :: ![Event]
  , rsDue      :: ![Int64]       -- ^ due time (ns from trace start) per event, non-decreasing
  , rsApplied  :: !Int
  , rsModel    :: !BuildModel
  , rsPaused   :: !Bool
  , rsSpeed    :: !Double        -- ^ trace seconds per wall second
  , rsClockNs  :: !Int64         -- ^ current trace time (ns from trace start)
  } deriving stock (Eq, Show)

data ReplayCmd
  = CmdTogglePause
  | CmdStep          -- ^ apply the next event (pauses)
  | CmdStepBack      -- ^ un-apply the last event (pauses)
  | CmdFaster
  | CmdSlower
  | CmdToStart
  | CmdToEnd
  | CmdQuit
  deriving stock (Eq, Show)

-- | Starts at trace time 0 with nothing applied.
newReplay :: Double -> Bool -> [Event] -> ReplayState
newReplay speed paused evs =
  ReplayState
    { rsEvents  = evs
    , rsDue     = dueTimes evs
    , rsApplied = 0
    , rsModel   = initialModel
    , rsPaused  = paused
    , rsSpeed   = clampSpeed speed
    , rsClockNs = 0
    }

dueTimes :: [Event] -> [Int64]
dueTimes evs =
  case NE.nonEmpty (filter (> 0) (map eventTimestamp evs)) of
    Nothing -> map (const 0) evs
    Just ts -> let t0 = F1.minimum ts
                   rel e = if eventTimestamp e <= 0 then 0 else eventTimestamp e - t0
               in drop 1 (scanl (\acc e -> max acc (rel e)) 0 evs)

clampSpeed :: Double -> Double
clampSpeed s
  | isNaN s || s <= 0 = 1
  | otherwise         = max 0.125 (min 256 s)

replayTotal :: ReplayState -> Int
replayTotal = length . rsEvents

replayAtEnd :: ReplayState -> Bool
replayAtEnd st = rsApplied st >= replayTotal st

-- | Key bindings: space pause, n/l step, p/h back, +/- speed, g/G start/end, q quit.
replayKey :: Char -> Maybe ReplayCmd
replayKey c = case c of
  ' ' -> Just CmdTogglePause
  'n' -> Just CmdStep
  'l' -> Just CmdStep
  'p' -> Just CmdStepBack
  'h' -> Just CmdStepBack
  '+' -> Just CmdFaster
  '=' -> Just CmdFaster
  '-' -> Just CmdSlower
  'g' -> Just CmdToStart
  'G' -> Just CmdToEnd
  'q' -> Just CmdQuit
  _   -> Nothing

-- | Applies a user command. 'CmdQuit' is handled by the caller and is a no-op here.
applyReplayCmd :: ReplayCmd -> ReplayState -> ReplayState
applyReplayCmd cmd st = case cmd of
  CmdTogglePause -> st { rsPaused = not (rsPaused st) }
  CmdStep        -> seekTo (rsApplied st + 1) st { rsPaused = True }
  CmdStepBack    -> seekTo (rsApplied st - 1) st { rsPaused = True }
  CmdFaster      -> st { rsSpeed = clampSpeed (rsSpeed st * 2) }
  CmdSlower      -> st { rsSpeed = clampSpeed (rsSpeed st / 2) }
  CmdToStart     -> seekTo 0 st
  CmdToEnd       -> seekTo (replayTotal st) st
  CmdQuit        -> st

-- | Moves to exactly @k@ applied events; the clock jumps to that event's due time.
-- Going backwards refolds from the start, so the model is always exactly
-- @foldEvents initialModel (take k events)@.
seekTo :: Int -> ReplayState -> ReplayState
seekTo k0 st =
  let k = max 0 (min (replayTotal st) k0)
      model
        | k >= rsApplied st = foldEvents (rsModel st) (take (k - rsApplied st) (drop (rsApplied st) (rsEvents st)))
        | otherwise         = foldEvents initialModel (take k (rsEvents st))
      clock = case drop (k - 1) (rsDue st) of
                (d : _) | k > 0 -> d
                _               -> 0
  in st { rsApplied = k, rsModel = model, rsClockNs = clock }

-- | Advances trace time by @wallNs * speed@ (unless paused) and applies every
-- event that has become due.
advanceReplay :: Int64 -> ReplayState -> ReplayState
advanceReplay wallNs st
  | rsPaused st = st
  | otherwise =
      let delta = fromIntegral (max 0 wallNs) * rsSpeed st :: Double
          room  = fromIntegral (maxBound - rsClockNs st) :: Double
          -- saturating: a huge step (e.g. a suspended terminal) must not wrap negative
          clock = if delta >= room then maxBound else rsClockNs st + round delta
          pending = zip (drop (rsApplied st) (rsEvents st)) (drop (rsApplied st) (rsDue st))
          due = map fst (takeWhile ((<= clock) . snd) pending)
          model = foldl' applyEvent (rsModel st) due
      in st { rsApplied = rsApplied st + length due, rsModel = model, rsClockNs = clock }

-- | One-line status: position, trace time, speed and the key bindings.
replayStatusLine :: ReplayState -> Text
replayStatusLine st =
  let secs = fromIntegral (rsClockNs st) / 1.0e9 :: Double
      state | replayAtEnd st = "end"
            | rsPaused st    = "paused"
            | otherwise      = "playing"
  in T.concat
       [ "replay ", state, "  event ", T.pack (show (rsApplied st)), "/", T.pack (show (replayTotal st))
       , "  t=", T.pack (show (fromIntegral (round (secs * 100) :: Int) / 100 :: Double)), "s"
       , "  x", T.pack (show (rsSpeed st))
       , "   [space pause  n/p step  +/- speed  g/G start/end  q quit]" ]
