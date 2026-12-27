-- |
-- Module      : Buildr.View.Timeline
-- Description : Slot-by-time lane timeline renderer from recorded Event Protocol v1 traces (audit §7-4).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.View.Timeline
  ( TimelineSpan (..)
  , extractTimelineSpans
  , assignLanes
  , renderTimeline
  ) where

import Buildr.Caps (TerminalCaps (tcGlyphSet))
import Buildr.Event
  ( Event (eventPayload, eventTimestamp)
  , EventPayload (..)
  , ModuleName (unModuleName)
  , UnitId
  )
import Buildr.Grammar (GlyphSet (GlyphAscii7), asciiFor)
import Buildr.Theme (SemanticRole (RoleChromeAccent, RoleStateCompiling, RoleStateDone), Theme)
import Buildr.View.Common (formatDurationMs, paintBoldWithCaps, paintRoleWithCaps)
import Data.Int (Int64)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | One module compilation interval extracted from an event stream.
data TimelineSpan = TimelineSpan
  { tsUnit     :: !UnitId
  , tsModule   :: !ModuleName
  , tsStartNs  :: !Int64
  , tsEndNs    :: !Int64
  , tsCritical :: !Bool
  } deriving stock (Eq, Show)

-- | Extracts module start/finish intervals and flags modules on the heaviest
-- dependency chain as critical (pure, total).
extractTimelineSpans :: [Event] -> [TimelineSpan]
extractTimelineSpans events =
  let (openMap, finished, maxT) = foldl' step (Map.empty, [], 0 :: Int64) events
      stillOpen = [ TimelineSpan uid m s (max s maxT) False | ((uid, m), s) <- Map.toList openMap ]
      allSpans = sortOn tsStartNs (finished <> stillOpen)
      critSet = criticalModules events
  in [ sp { tsCritical = Set.member (unModuleName (tsModule sp)) critSet } | sp <- allSpans ]
  where
    step (openM, doneAcc, maxT) ev =
      let t = max 0 (eventTimestamp ev)
          maxT' = max maxT t
      in case eventPayload ev of
           PayloadModuleStarted uid m _ _ _ _ _ ->
             (Map.insertWith (\_ old -> old) (uid, m) t openM, doneAcc, maxT')
           PayloadModuleFinished uid m ->
             case Map.lookup (uid, m) openM of
               Just s  -> (Map.delete (uid, m) openM, TimelineSpan uid m s (max s t) False : doneAcc, maxT')
               Nothing -> (openM, doneAcc, maxT')
           _ -> (openM, doneAcc, maxT')

-- | Identifies module names belonging to the longest measured span.
criticalModules :: [Event] -> Set.Set Text
criticalModules events =
  let rawSpans = foldl' (\acc ev -> case eventPayload ev of
          PayloadModuleStarted uid m _ _ _ _ _ -> Map.insertWith (\_ old -> old) (uid, m) (eventTimestamp ev, eventTimestamp ev) acc
          PayloadModuleFinished uid m -> Map.adjust (\(s, _) -> (s, max s (eventTimestamp ev))) (uid, m) acc
          _ -> acc) Map.empty events
  in case sortOn (\(_, (s, e)) -> negate (e - s)) (Map.toList rawSpans) of
       ((_, m), _) : _ -> Set.singleton (unModuleName m)
       []              -> Set.empty

-- | Greedily packs intervals into the minimum number of non-overlapping lanes.
assignLanes :: [TimelineSpan] -> [[TimelineSpan]]
assignLanes spans = map reverse (foldl' place [] (sortOn tsStartNs spans))
  where
    place [] sp = [[sp]]
    place (lane : rest) sp = case lane of
      (prev : _) | tsEndNs prev <= tsStartNs sp -> (sp : lane) : rest
      _ -> lane : place rest sp

-- | Renders a slot-by-time lane timeline bounded to @totalCols@ columns.
renderTimeline :: TerminalCaps -> Theme -> Int -> [Event] -> Text
renderTimeline caps theme totalCols events =
  let gs = tcGlyphSet caps
      spans = extractTimelineSpans events
      lanes = assignLanes spans
      chartW = max 20 (totalCols - 10)
      maxEndNs = foldl' (\acc sp -> max acc (tsEndNs sp)) 0 spans
      (critCh, normCh, idleCh) = case gs of
        GlyphAscii7 -> ('#', '=', ' ')
        _           -> ('█', '░', ' ')
      header = paintBoldWithCaps caps theme RoleChromeAccent "buildr timeline (slots over time):"
  in if null spans || maxEndNs <= 0
       then asciiFor gs (T.unlines [header, "  (no module timing spans recorded)"])
       else
         let colOf ns = max 0 (min (chartW - 1) (fromIntegral ((fromIntegral ns * fromIntegral chartW :: Integer) `div` fromIntegral maxEndNs)))
             renderLane idx laneSpans =
               let cells =
                     [ if any (\sp -> c >= colOf (tsStartNs sp) && c <= max (colOf (tsStartNs sp)) (colOf (tsEndNs sp) - 1) && tsCritical sp) laneSpans
                         then critCh
                         else if any (\sp -> c >= colOf (tsStartNs sp) && c <= max (colOf (tsStartNs sp)) (colOf (tsEndNs sp) - 1)) laneSpans
                                then normCh
                                else idleCh
                     | c <- [0 .. chartW - 1]
                     ]
                   label = T.justifyRight 7 ' ' ("slot " <> T.pack (show (idx :: Int))) <> "  "
                   body = paintRoleWithCaps caps theme (if any tsCritical laneSpans then RoleStateDone else RoleStateCompiling) (T.pack cells)
               in label <> body
             axisStart = "0s"
             axisEnd = formatDurationMs (maxEndNs `div` 1_000_000)
             gap = max 1 (chartW - T.length axisStart - T.length axisEnd)
             axis = T.replicate 9 " " <> axisStart <> T.replicate gap " " <> axisEnd
             legend = T.replicate 9 " " <> T.singleton critCh <> " longest span   " <> T.singleton normCh <> " compiling"
             linesOut = [header] <> zipWith renderLane [1 ..] lanes <> [axis, legend]
         in asciiFor gs (T.unlines linesOut)
