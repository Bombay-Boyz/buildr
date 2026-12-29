-- |
-- Module      : Buildr.View.Timeline
-- Description : Slot-by-time lane timeline renderer from recorded Event Protocol v1 traces ().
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
import Buildr.Dashboard.Projection (Topo (topoOrder, topoPreds), mkTopo)
import Buildr.Event
  ( Event (eventPayload, eventTimestamp)
  , EventPayload (..)
  , ModuleName
  , UnitId
  )
import Buildr.Grammar (GlyphSet (GlyphAscii7), asciiFor)
import Buildr.Model
  ( BuildModel (bmUnits)
  , ModuleInfo (miDependencies, miName)
  , UnitInfo (uiId, uiModules)
  , foldEvents
  , initialModel
  )
import Buildr.Theme (SemanticRole (RoleChromeAccent, RoleStateCompiling, RoleStateDone), Theme)
import Buildr.View.Common (formatDurationMs, paintBoldWithCaps, paintRoleWithCaps)
import Data.Int (Int64)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

maxBy :: (a -> a -> Ordering) -> [a] -> Maybe a
maxBy _ [] = Nothing
maxBy cmp (x0 : xs) = Just (foldl' (\best x -> if cmp x best == GT then x else best) x0 xs)

-- | One module compilation interval extracted from an event stream.
data TimelineSpan = TimelineSpan
  { tsUnit :: !UnitId
  , tsModule :: !ModuleName
  , tsStartNs :: !Int64
  , tsEndNs :: !Int64
  , tsCritical :: !Bool
  }
  deriving stock (Eq, Show)

-- | Extracts module start/finish intervals and flags modules on the heaviest
-- dependency chain as critical (falling back to the single longest measured
-- span when no dependency edges are present or the graph is cyclic).
extractTimelineSpans :: [Event] -> [TimelineSpan]
extractTimelineSpans events =
  let allSpans = rawTimelineSpans events
      (_, critSet) = criticalChain events allSpans
   in [sp{tsCritical = Set.member (tsUnit sp, tsModule sp) critSet} | sp <- allSpans]

rawTimelineSpans :: [Event] -> [TimelineSpan]
rawTimelineSpans events =
  let (openMap, finished, maxT) = foldl' step (Map.empty, [], 0 :: Int64) events
      stillOpen = [TimelineSpan uid m s (max s maxT) False | ((uid, m), s) <- Map.toList openMap]
   in sortOn tsStartNs (finished <> stillOpen)
 where
  step (openM, doneAcc, maxT) ev =
    let t = max 0 (eventTimestamp ev)
        maxT' = max maxT t
     in case eventPayload ev of
          PayloadModuleStarted uid m _ _ _ _ _ ->
            (Map.insertWith (\_ old -> old) (uid, m) t openM, doneAcc, maxT')
          PayloadModuleFinished uid m ->
            case Map.lookup (uid, m) openM of
              Just s -> (Map.delete (uid, m) openM, TimelineSpan uid m s (max s t) False : doneAcc, maxT')
              Nothing -> (openM, doneAcc, maxT')
          _ -> (openM, doneAcc, maxT')

-- | Computes @(isDependencyChain, criticalKeys)@ from the event stream and
-- extracted spans using 'Buildr.Dashboard.Projection.mkTopo' longest-path DP.
criticalChain :: [Event] -> [TimelineSpan] -> (Bool, Set (UnitId, ModuleName))
criticalChain events spans =
  let durMap = Map.fromListWith max [((tsUnit sp, tsModule sp), max 0 (tsEndNs sp - tsStartNs sp)) | sp <- spans]
      nodes = Map.keys durMap
      model = foldEvents initialModel events
      rawEdges =
        [ ((uiId u, d), (uiId u, miName mi))
        | u <- Map.elems (bmUnits model)
        , mi <- Map.elems (uiModules u)
        , Map.member (uiId u, miName mi) durMap
        , d <- Set.toList (miDependencies mi)
        , Map.member (uiId u, d) durMap
        ]
      longestSingle = case sortOn (negate . snd) (Map.toList durMap) of
        (k, _) : _ -> Set.singleton k
        [] -> Set.empty
   in if null rawEdges
        then (False, longestSingle)
        else case mkTopo nodes rawEdges of
          Left _cyclic -> (False, longestSingle)
          Right topo ->
            let step acc k =
                  let w = Map.findWithDefault 0 k durMap
                      cands = [(t, Just d) | d <- Map.findWithDefault [] k (topoPreds topo), Just (t, _) <- [Map.lookup d acc]]
                      (pre, from) = fromMaybe (0, Nothing) (maxBy (\(t1, _) (t2, _) -> compare t1 t2) cands)
                   in Map.insert k (pre + w, from) acc
                best = foldl' step Map.empty (topoOrder topo)
                walk k acc = case Map.lookup k best of
                  Just (_, Just p) -> walk p (k : acc)
                  _ -> k : acc
             in case maxBy (\(_, (t1, _)) (_, (t2, _)) -> compare t1 t2) (Map.toList best) of
                  Nothing -> (False, longestSingle)
                  Just (endK, _) ->
                    let chain = walk endK []
                     in (length chain > 1, Set.fromList chain)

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
      rawSpans = rawTimelineSpans events
      (isChain, critSet) = criticalChain events rawSpans
      spans = [sp{tsCritical = Set.member (tsUnit sp, tsModule sp) critSet} | sp <- rawSpans]
      lanes = assignLanes spans
      chartW = max 20 (totalCols - 10)
      maxEndNs = foldl' (\acc sp -> max acc (tsEndNs sp)) 0 spans
      (critCh, normCh, idleCh) = case gs of
        GlyphAscii7 -> ('#', '=', ' ')
        _ -> ('█', '░', ' ')
      header = paintBoldWithCaps caps theme RoleChromeAccent "buildr timeline (slots over time):"
   in if null spans || maxEndNs <= 0
        then asciiFor gs (T.unlines [header, "  (no module timing spans recorded)"])
        else
          let colOf ns = max 0 (min (chartW - 1) (fromIntegral ((fromIntegral ns * fromIntegral chartW :: Integer) `div` fromIntegral maxEndNs)))
              renderLane idx laneSpans =
                let cells =
                      [ if any (\sp -> c >= colOf (tsStartNs sp) && c <= max (colOf (tsStartNs sp)) (colOf (tsEndNs sp) - 1) && tsCritical sp) laneSpans
                          then critCh
                          else
                            if any (\sp -> c >= colOf (tsStartNs sp) && c <= max (colOf (tsStartNs sp)) (colOf (tsEndNs sp) - 1)) laneSpans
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
              critLbl = if isChain then " critical path   " else " longest span   "
              legend = T.replicate 9 " " <> T.singleton critCh <> critLbl <> T.singleton normCh <> " compiling"
              linesOut = [header] <> zipWith renderLane [1 ..] lanes <> [axis, legend]
           in asciiFor gs (T.unlines linesOut)
