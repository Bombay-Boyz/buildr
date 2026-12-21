-- |
-- Module      : Buildr.Dashboard.Projection
-- Description : Pure Rev 1.2 Dashboard analytical projection and critical-path calculation.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Dashboard.Projection
  ( -- * Options & Defaults
    DashboardOptions (..)
  , defaultDashboardOptions
  , dashboardOptionsFromEvents
    -- * Projection Types
  , PhaseShare (..)
  , CriticalPathInfo (..)
  , CriticalPathResult (..)
  , Topo (..)
  , mkTopo
  , DashboardProjection (..)
    -- * Pure Analytics Helpers
  , deduplicateDiagnostics
  , phaseDistributionLargestRemainder
  , moduleMeasuredMs
  , computeDashboardCriticalPath
  , projectDashboard
  , finalityLabel
  , roundTo10ms
  ) where

import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , Event (..)
  , EventPayload (..)
  , GraphCoverage (..)
  , ModuleName (..)
  , PlanUnit (..)
  , SourceSpan (..)
  , UnitId (..)
  )
import Buildr.Model
  ( BuildFinality (..)
  , BuildModel (..)
  , DiagnosticRecord (..)
  , DurationKind (..)
  , ModuleInfo (..)
  , ModuleStatus (..)
  , ModuleTiming (..)
  , UnitInfo (..)
  )
import Data.Int (Int64)
import Data.List (sortBy, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | Optional external context passed into the pure dashboard renderer.
data DashboardOptions = DashboardOptions
  { doWallNs         :: !(Maybe Int64)
    -- ^ Completed build wall time from @BuildDone.wallNs@, when present.
  , doElapsedNs      :: !(Maybe Int64)
    -- ^ Monotonic invocation-to-termination interval when @BuildDone.wallNs@ is absent.
  , doUsualTime      :: !(Maybe Int64)
    -- ^ Comparable median build duration in ms for overrun detection.
  , doUsualSamples   :: !Int
    -- ^ Sample count backing 'doUsualTime'.
  , doComparisonLine :: !(Maybe Text)
    -- ^ Optional pre-rendered @vs previous comparable build@ comparison line.
  , doHistoryLoaded  :: !(Map (UnitId, ModuleName) Int64)
    -- ^ Per-module upper-median duration estimates in ms from history cache.
  , doUnitMeta       :: !(Map UnitId PlanUnit)
    -- ^ Optional plan metadata providing package version and component label.
  } deriving stock (Eq, Show)

-- | Empty default options when no history or external wall-time context is supplied.
defaultDashboardOptions :: DashboardOptions
defaultDashboardOptions = DashboardOptions
  { doWallNs         = Nothing
  , doElapsedNs      = Nothing
  , doUsualTime      = Nothing
  , doUsualSamples   = 0
  , doComparisonLine = Nothing
  , doHistoryLoaded  = Map.empty
  , doUnitMeta       = Map.empty
  }

-- | Extract 'doWallNs', fallback 'doElapsedNs', and 'PlanUnit' metadata from an event stream.
dashboardOptionsFromEvents :: [Event] -> DashboardOptions
dashboardOptionsFromEvents = foldl' step defaultDashboardOptions
  where
    step acc ev =
      let t = eventTimestamp ev
          accT = if t > 0
                   then acc { doElapsedNs = Just (max t (fromMaybe 0 (doElapsedNs acc))) }
                   else acc
      in case eventPayload ev of
           PayloadPlanReady pus ->
             let meta = foldl' (\m pu -> Map.insert (puId pu) pu m) (doUnitMeta accT) pus
             in accT { doUnitMeta = meta }
           PayloadBuildDone _ _ wallNs ->
             accT { doWallNs = if wallNs > 0 then Just wallNs else doWallNs accT }
           _ -> accT

-- | One slice of reported compiler phase work with largest-remainder integer percentage.
data PhaseShare = PhaseShare
  { psLabel   :: !Text
  , psMs      :: !Int64
  , psPercent :: !Int
  } deriving stock (Eq, Show)

-- | Summary of an acyclic critical path (total record fields; no partial selectors).
data CriticalPathInfo = CriticalPathInfo
  { cpDurationMs     :: !Int64
  , cpNodes          :: ![(UnitId, ModuleName)]
  , cpPartialGraph   :: !Bool
  , cpIncompleteTime :: !Bool
  , cpEstimatedNodes :: !Int
  } deriving stock (Eq, Show)

-- | Result of deterministic Kahn critical-path computation over non-@SOURCE@ edges.
data CriticalPathResult
  = CpPath !CriticalPathInfo
  | CpCyclic
  | CpNoEdges !(Maybe ((UnitId, ModuleName), Int64))
  | CpEmpty
  deriving stock (Eq, Show)

-- | Pure analytical projection derived solely from 'DashboardOptions', 'BuildModel', and 'BuildFinality'.
data DashboardProjection = DashboardProjection
  { dpFinality        :: !BuildFinality
  , dpDurationLabel   :: !(Maybe Text)
  , dpDurationMs      :: !(Maybe Int64)
  , dpDurationKind    :: !(Maybe Text)
  , dpOverrunText     :: !(Maybe Text)
  , dpErrors          :: !Int
  , dpWarnings        :: !Int
  , dpUniqueDiags     :: ![DiagnosticRecord]
  , dpKnownModules    :: !Int
  , dpGraphComplete   :: !Bool
  , dpPhases          :: ![PhaseShare]
  , dpTopTimings      :: ![((UnitId, ModuleName), Int64)]
  , dpOmittedTimings  :: !Int
  , dpCriticalPath    :: !CriticalPathResult
  , dpRemainingTimed  :: !Int
  , dpRemainingUntimed :: !Int
  , dpOverallEtaMs    :: !(Maybe Int64)
  , dpBusySlots       :: !Int
  , dpTotalSlots      :: !Int
  } deriving stock (Eq, Show)

-- | Round monotonic nanoseconds to the nearest 10 ms for display only.
roundTo10ms :: Int64 -> Int64
roundTo10ms ns
  | ns <= 0   = 0
  | otherwise = ((ns + 5_000_000) `div` 10_000_000) * 10

-- | Distinct finality labels per Dashboard Rev 1.2.
finalityLabel :: BuildFinality -> Text
finalityLabel = \case
  FinalRunning     -> "BUILDING"
  FinalSuccess     -> "SUCCESS"
  FinalFailure     -> "FAILED"
  FinalCancelled   -> "CANCELLED"
  FinalInterrupted -> "INTERRUPTED / INCOMPLETE"
  FinalBuildrError -> "BUILDR ERROR"

-- | Deduplicate diagnostic records by
-- @(drUnit, file, startLine, startCol, endLine, endCol, code, message)@,
-- preserving arrival order (ascending 'drArrivalIndex').
deduplicateDiagnostics :: [DiagnosticRecord] -> [DiagnosticRecord]
deduplicateDiagnostics recs = go Set.empty [] (sortOn drArrivalIndex recs)
  where
    key r =
      let p = drPayload r
          sp = diagSpan p
      in ( drUnit r
         , spanFile sp
         , spanStartLine sp
         , spanStartCol sp
         , spanEndLine sp
         , spanEndCol sp
         , diagCode p
         , diagMessage p
         )
    go _ acc [] = reverse acc
    go seen acc (r : rs) =
      let k = key r
      in if Set.member k seen
           then go seen acc rs
           else go (Set.insert k seen) (r : acc) rs

-- | Compute top 4 phase totals descending (ties alphabetically) + @Other@,
-- allocating integer percentages via largest-remainder so they sum to 100.
-- Returns @[]@ when the total phase time is @<= 0@.
phaseDistributionLargestRemainder :: Map Text Int64 -> [PhaseShare]
phaseDistributionLargestRemainder raw =
  let positive = filter (\(_, v) -> v > 0) (Map.toList raw)
      sorted = sortBy (\(l1, v1) (l2, v2) -> compare (Down v1, l1) (Down v2, l2)) positive
      (top4, rest) = splitAt 4 sorted
      otherMs = sum (map snd rest)
      buckets = top4 <> [("Other", otherMs) | otherMs > 0]
      totalMs = sum (map snd buckets)
  in if totalMs <= 0
       then []
       else
         let withExact =
               [ (lbl, ms, exactFloor, remNum, idx)
               | (idx, (lbl, ms)) <- zip [0 :: Int ..] buckets
               , let num = fromIntegral ms * (100 :: Integer)
                     den = fromIntegral totalMs :: Integer
                     exactFloor = fromIntegral (num `div` den) :: Int
                     remNum = num `mod` den
               ]
             deficit = 100 - sum [ f | (_, _, f, _, _) <- withExact ]
             bumpOrder = map (\(_, _, _, _, i) -> i)
               (sortBy (\(_, _, _, r1, i1) (_, _, _, r2, i2) -> compare (Down r1, i1) (Down r2, i2)) withExact)
             bumpSet = Set.fromList (take (max 0 deficit) bumpOrder)
         in [ PhaseShare lbl ms (f + if Set.member idx bumpSet then 1 else 0)
            | (lbl, ms, f, _, idx) <- withExact
            ]

-- | Measured duration in ms for a module, preferring positive phase sum then observed elapsed.
moduleMeasuredMs :: Int64 -> ModuleInfo -> (Maybe Int64, Bool)
moduleMeasuredMs clockNs mi =
  let phaseSum = sum (map fst (Map.elems (miPhases mi)))
  in if phaseSum > 0
       then (Just phaseSum, True)
       else case miTiming mi of
         Just t | Just d <- mtDurationMs t, d > 0 ->
           (Just d, mtDurationKind t == DurationPhaseSum)
         _ -> case miStatus mi of
           ModDone d _ | d > 0 -> (Just d, False)
           ModCompiling _
             | Just s <- miStartNs mi, clockNs > s ->
                 (Just ((clockNs - s) `div` 1_000_000), False)
           _ -> (Nothing, False)

-- | Verified topological ordering built by 'mkTopo'.
-- Counts any dangling, self, or duplicate edges dropped during validation so
-- callers can surface degraded graph completeness explicitly instead of
-- silently discarding edges.
data Topo a = Topo
  { topoOrder   :: ![a]
  , topoPreds   :: !(Map a [a])
  , topoDropped :: !Int
  } deriving stock (Eq, Show)

-- | Validates nodes and directed edges, returning either the nodes involved in
-- a cycle ('Left') or a deterministic Kahn topological ordering ('Right').
mkTopo :: Ord a => [a] -> [(a, a)] -> Either [a] (Topo a)
mkTopo rawNodes rawEdges =
  let nodeSet = Set.fromList rawNodes
      nodes   = Set.toAscList nodeSet
      (validSet, dropped) = foldl' classify (Set.empty, 0 :: Int) rawEdges
      classify (seen, d) e@(u, v)
        | u == v || not (Set.member u nodeSet) || not (Set.member v nodeSet) = (seen, d + 1)
        | Set.member e seen = (seen, d + 1)
        | otherwise = (Set.insert e seen, d)
      edges = Set.toAscList validSet
      adj = Map.fromListWith (flip (<>)) [ (u, [v]) | (u, v) <- edges ]
      predsMap = Map.fromListWith (flip (<>)) [ (v, [u]) | (u, v) <- edges ]
      inDeg0 = Map.fromListWith (+)
        ([ (n, 0 :: Int) | n <- nodes ] <> [ (v, 1) | (_, v) <- edges ])
      ready0 = Set.fromList [ n | (n, d) <- Map.toList inDeg0, d == 0 ]
      goKahn acc deg ready
        | Set.null ready = reverse acc
        | otherwise =
            let (cur, rest0) = Set.deleteFindMin ready
                nbrs = Map.findWithDefault [] cur adj
                (deg', ready') = foldl' dec (deg, rest0) nbrs
            in goKahn (cur : acc) deg' ready'
      dec (deg, rq) v =
        let d' = Map.findWithDefault 0 v deg - 1
            rq' = if d' == 0 then Set.insert v rq else rq
        in (Map.insert v d' deg, rq')
      order = goKahn [] inDeg0 ready0
  in if length order /= Set.size nodeSet
       then Left [ n | n <- nodes, n `notElem` order ]
       else Right (Topo order predsMap dropped)

-- | Deterministic Kahn critical-path computation over intra-unit non-@SOURCE@ edges (§11).
computeDashboardCriticalPath :: DashboardOptions -> BuildModel -> CriticalPathResult
computeDashboardCriticalPath opts model =
  let allMods =
        [ ((uiId u, miName mi), mi)
        | u <- Map.elems (bmUnits model)
        , mi <- Map.elems (uiModules u)
        ]
      modMap = Map.fromList allMods
      nodes = Map.keys modMap
  in if null nodes
       then CpEmpty
       else
         let -- Directed edge (dep -> target) for non-SOURCE local dependencies within the same unit.
             rawEdges =
               [ ((uid, dep), (uid, name))
               | ((uid, name), mi) <- allMods
               , dep <- Set.toList (miDependencies mi)
               ]
             localUnits = bmLocalUnits model
             checkedUnits =
               if Set.null localUnits
                 then Map.keys (bmUnits model)
                 else Set.toList localUnits
             isGraphComplete =
               not (null checkedUnits)
                 && all (\uid -> Map.lookup uid (bmGraphCoverage model) == Just GraphComplete) checkedUnits
             nodeWeight k mi =
               let (mMeas, _) = moduleMeasuredMs (bmClockNs model) mi
               in case mMeas of
                    Just d | d > 0 -> (d, False, False) -- (ms, isEstimated, isMissing)
                    _ -> case miStatus mi of
                      ModSkipped _   -> (0, False, False)
                      ModFailed _    -> (0, False, True)
                      ModBlocked _   -> (0, False, False)
                      ModNotReached  -> (0, False, False)
                      ModPending     -> case Map.lookup k (doHistoryLoaded opts) of
                        Just est | est > 0 -> (est, True, False)
                        _                  -> (0, False, True)
                      ModCompiling _ -> case Map.lookup k (doHistoryLoaded opts) of
                        Just est | est > 0 -> (est, True, False)
                        _                  -> (0, False, True)
                      ModDone _ _    -> (0, False, True)
         in case mkTopo nodes rawEdges of
              Left _ -> CpCyclic
              Right (Topo topo predsMap dropped)
                | Map.null predsMap ->
                    let measured =
                          [ (k, d)
                          | (k, mi) <- allMods
                          , (Just d, _) <- [moduleMeasuredMs (bmClockNs model) mi]
                          , d > 0
                          ]
                    in case sortBy (\(k1, d1) (k2, d2) -> compare (Down d1, k1) (Down d2, k2)) measured of
                         (best : _) -> CpNoEdges (Just best)
                         []         -> CpNoEdges Nothing
                | otherwise ->
                    let pickBest [] = (0, [], 0, False)
                        pickBest (x : xs) = foldl' (\acc cur -> if better cur acc then cur else acc) x xs
                        better (c1, p1, _, _) (c2, p2, _, _)
                          | c1 /= c2  = c1 > c2
                          | otherwise = case (p1, p2) of
                              (h1 : _, h2 : _) -> h1 < h2
                              _                -> False
                        step (dp, degraded) n =
                          case Map.lookup n modMap of
                            Nothing -> (dp, True)
                            Just mi ->
                              let (w, isEst, isMiss) = nodeWeight n mi
                                  preds = Map.findWithDefault [] n predsMap
                                  found = mapMaybe (`Map.lookup` dp) preds
                                  missed = length found /= length preds
                                  (pc, pp, pest, pmiss) = pickBest found
                                  estAdd = if isEst then 1 else 0
                              in (Map.insert n (pc + w, n : pp, pest + estAdd, pmiss || isMiss) dp, degraded || missed)
                        (dpFinal, dpDegraded) = foldl' step (Map.empty, False) topo
                        (dur, revPath, estN, miss) = pickBest (Map.elems dpFinal)
                    in CpPath CriticalPathInfo
                         { cpDurationMs     = dur
                         , cpNodes          = reverse revPath
                         , cpPartialGraph   = not isGraphComplete || dpDegraded || dropped > 0
                         , cpIncompleteTime = miss || dpDegraded
                         , cpEstimatedNodes = estN
                         }

-- | Compute the pure 'DashboardProjection' for a model, options, and finality.
projectDashboard :: DashboardOptions -> BuildFinality -> BuildModel -> DashboardProjection
projectDashboard opts finality model =
  let uniqueDiags = deduplicateDiagnostics (bmDiagnosticRecords model)
      errCount = length [ () | r <- uniqueDiags, diagSeverity (drPayload r) == SeverityError ]
      warnCount = length [ () | r <- uniqueDiags, diagSeverity (drPayload r) == SeverityWarning ]
      (durLabel, durMs, durKind) = case (doWallNs opts, doElapsedNs opts) of
        (Just w, _)  -> (Just "wall time", Just (roundTo10ms w), Just "observed")
        (_, Just el) -> (Just "elapsed before interruption", Just (roundTo10ms el), Just "observed")
        _            -> (Nothing, Nothing, Nothing)
      overrunTxt = case (durMs, doUsualTime opts) of
        (Just el, Just med)
          | med > 0 && el * 2 > med * 3 ->
              let diffS = max 1 ((el - med + 500) `div` 1000)
              in Just ("+" <> T.pack (show diffS) <> "s vs usual")
        _ -> Nothing
      allMods =
        [ ((uiId u, miName mi), mi)
        | u <- Map.elems (bmUnits model)
        , mi <- Map.elems (uiModules u)
        ]
      localUnits = bmLocalUnits model
      checkedUnits =
        if Set.null localUnits
          then Map.keys (bmUnits model)
          else Set.toList localUnits
      graphComplete =
        not (null checkedUnits)
          && all (\uid -> Map.lookup uid (bmGraphCoverage model) == Just GraphComplete) checkedUnits
      phaseSums = foldl' (\acc (_, mi) ->
        Map.foldlWithKey' (\a k (ms, _) -> if ms > 0 then Map.insertWith (+) k ms a else a) acc (miPhases mi)
        ) Map.empty allMods
      phases = phaseDistributionLargestRemainder phaseSums
      measuredList = sortBy (\(k1, d1) (k2, d2) -> compare (Down d1, k1) (Down d2, k2))
        [ (k, d)
        | (k, mi) <- allMods
        , (Just d, _) <- [moduleMeasuredMs (bmClockNs model) mi]
        , d > 0
        ]
      (top4, restMeasured) = splitAt 4 measuredList
      remaining =
        [ k
        | (k, mi) <- allMods
        , case miStatus mi of
            ModPending     -> True
            ModCompiling _ -> True
            _              -> False
        ]
      remTimedVals = mapMaybe (\k -> do v <- Map.lookup k (doHistoryLoaded opts); if v > 0 then Just v else Nothing) remaining
      remTimed = length remTimedVals
      remUntimed = length remaining - remTimed
      overallEta =
        if not (null remaining) && remUntimed == 0
          then Just (sum remTimedVals)
          else Nothing
  in DashboardProjection
       { dpFinality         = finality
       , dpDurationLabel    = durLabel
       , dpDurationMs       = durMs
       , dpDurationKind     = durKind
       , dpOverrunText      = overrunTxt
       , dpErrors           = errCount
       , dpWarnings         = warnCount
       , dpUniqueDiags      = uniqueDiags
       , dpKnownModules     = length allMods
       , dpGraphComplete    = graphComplete
       , dpPhases           = phases
       , dpTopTimings       = top4
       , dpOmittedTimings   = length restMeasured
       , dpCriticalPath     = computeDashboardCriticalPath opts model
       , dpRemainingTimed   = remTimed
       , dpRemainingUntimed = remUntimed
       , dpOverallEtaMs     = overallEta
       , dpBusySlots        = bmBusySlots model
       , dpTotalSlots       = bmTotalSlots model
       }
