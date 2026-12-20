{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
-- |
-- Module      : Buildr.Dashboard
-- Description : Pure Rev 1.2 Dashboard projection and responsive terminal renderer.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure, deterministic, zero-IO Dashboard renderer implementing Step 4 of the
-- Dashboard Rev 1.2 specification behind @--view dashboard@.
module Buildr.Dashboard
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
  , computeDashboardCriticalPath
  , projectDashboard
    -- * Responsive Renderer
  , renderDashboard
  , finalityLabel
  , roundTo10ms
  ) where

import Buildr.Caps (TerminalCaps (..), TerminalDimensions (..))
import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , Event (..)
  , EventPayload (..)
  , GraphCoverage (..)
  , ModuleName (..)
  , PackageName (..)
  , PlanUnit (..)
  , SourceSpan (..)
  , UnitId (..)
  )
import Buildr.Grammar
  ( GlyphSet (..)
  , VisualState (..)
  , asciiFor
  , stateGlyphForSet
  )
import Buildr.Model
  ( BuildFinality (..)
  , BuildModel (..)
  , BuildStartedMeta (..)
  , DiagnosticRecord (..)
  , DurationKind (..)
  , ModuleInfo (..)
  , ModuleStatus (..)
  , ModuleTiming (..)
  , UnitInfo (..)
  , UnitStatus (..)
  , countModulesByStatus
  )
import Buildr.Terminal.Sanitize (SanitizePolicy (StripAll), sanitize, unSafeText)
import Buildr.Theme (ColorDepth (..), SemanticRole (..), Theme (..), renderColorByDepth, semanticRoleToAnsi16)
import Buildr.Width (truncateToCols, visibleWidth)
import Data.Int (Int64)
import Data.List (partition, sortBy, sortOn)
import qualified Data.Foldable1 as F1
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, fromMaybe, mapMaybe)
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

-- | Deterministic Kahn critical-path computation over intra-unit non-@SOURCE@ edges (§11).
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

-- | Pure responsive Dashboard renderer (zero IO, deterministic).
renderDashboard
  :: TerminalCaps
  -> Theme
  -> TerminalDimensions
  -> DashboardOptions
  -> BuildFinality
  -> BuildModel
  -> Text
renderDashboard caps theme dims opts finality model
  | cols < 60 || rows < 10 =
      let zen = renderCompactZen caps theme opts finality model
      in if cols > 0
           then T.unlines (map (clipLine gs cols) (T.lines zen))
           else asciiFor gs zen
  | otherwise =
      let proj = projectDashboard opts finality model
          budget = max 1 (rows - 1)
          hierW = max 10 (cols - 30)
          showVersion = hierW >= 24

          -- Tiered analytics lines by breakpoint
          analyticsCandidates
            | cols >= 100 && rows >= 20 = fullAnalytics proj opts
            | cols >= 80 && rows >= 18  = compactAnalytics proj
            | otherwise                 = []

          -- Section 1: identity / status (never dropped)
          headerLine = clipLine gs cols (renderIdentityLine caps theme proj model)
          -- Section 2: duration / warnings / history (suppressed only if extreme height squeeze)
          metaLine = clipLine gs cols (renderMetricsLine caps theme proj opts)
          -- Section 3: tree header (never dropped)
          treeHeader = clipLine gs cols (renderTreeHeader caps theme hierW)
          -- Section 6: legend/footer (dropped after analytics when tight)
          footerLine = clipLine gs cols (renderFooterLine caps theme gs cols)

          -- Build hierarchy rows split into pinned vs droppable recent Done
          hierItems = buildHierarchyRows caps theme opts proj model hierW showVersion
          pinnedRows = [ r | r <- hierItems, hrPinned r ]
          otherRows = [ r | r <- hierItems, not (hrPinned r) ]

          fixedTop = [headerLine, metaLine, treeHeader]
          fixedTopLen = length fixedTop -- 3

          -- Try fitting full layout: fixedTop + hierarchy + analytics + footer <= budget
          availAfterTop = budget - fixedTopLen
          (chosenHier, chosenAnalytics, chosenFooter) =
            fitBudget hierItems pinnedRows otherRows analyticsCandidates footerLine availAfterTop
          allLines =
            fixedTop
              <> map (clipLine gs cols . hrText) chosenHier
              <> map (clipLine gs cols) chosenAnalytics
              <> map (clipLine gs cols) chosenFooter
      in T.unlines allLines
  where
    cols = tdCols dims
    rows = tdRows dims
    gs = tcGlyphSet caps

data HierRow = HierRow
  { hrPinned :: !Bool
  , hrText   :: !Text
  }

fitBudget
  :: [HierRow]
  -> [HierRow]
  -> [HierRow]
  -> [Text]
  -> Text
  -> Int
  -> ([HierRow], [Text], [Text])
fitBudget allRows pinned other analytics footer availAfterTop
  -- Case 1: everything fits cleanly (preserve tree order)
  | length allRows + length analytics + 1 <= availAfterTop =
      (allRows, analytics, [footer])
  -- Case 2: drop analytics first, keep footer (preserve tree order)
  | length allRows + 1 <= availAfterTop =
      let room = availAfterTop - (length allRows + 1)
      in (allRows, take (max 0 room) analytics, [footer])
  -- Case 3: drop footer too, keep all hierarchy rows (preserve tree order)
  | length allRows <= availAfterTop =
      (allRows, [], [])
  -- Case 4: drop non-pinned (recent Done / folded) rows and show truncation indicator
  | length pinned + 1 <= availAfterTop =
      let roomForOther = max 0 (availAfterTop - length pinned - 1)
          kept = keepInOrder roomForOther allRows
          dropped = length other - min roomForOther (length other)
          truncRow = HierRow False ("… " <> T.pack (show dropped) <> " more rows (window too short)")
      in (kept <> [truncRow], [], [])
  | length pinned <= availAfterTop =
      (pinned, [], [])
  -- Case 5: pinned rows alone exceed budget; keep all pinned + explicit warning footer
  | otherwise =
      (pinned, [], ["! window too short for pinned rows"])
  where
    keepInOrder _ [] = []
    keepInOrder budgetOther (r : rs)
      | hrPinned r      = r : keepInOrder budgetOther rs
      | budgetOther > 0 = r : keepInOrder (budgetOther - 1) rs
      | otherwise       = keepInOrder 0 rs

clipLine :: GlyphSet -> Int -> Text -> Text
clipLine gs cols txt = asciiFor gs (truncateToCols cols (asciiFor gs txt))

paintRoleDash :: TerminalCaps -> Theme -> SemanticRole -> Text -> Text
paintRoleDash caps theme role txt
  | themeName theme == "plain" || tcColorDepth caps == DepthMonochrome = txt
  | otherwise =
      let depth = tcColorDepth caps
      in case Map.lookup role (themePalette theme) of
           Just col ->
             let esc = renderColorByDepth depth col role
             in if T.null esc then txt else esc <> txt <> "\ESC[0m"
           Nothing ->
             let esc = semanticRoleToAnsi16 role
             in if T.null esc then txt else esc <> txt <> "\ESC[0m"

paintBoldDash :: TerminalCaps -> Theme -> SemanticRole -> Text -> Text
paintBoldDash caps theme role txt
  | themeName theme == "plain" || tcColorDepth caps == DepthMonochrome = "\ESC[1m" <> txt <> "\ESC[0m"
  | otherwise =
      let depth = tcColorDepth caps
      in case Map.lookup role (themePalette theme) of
           Just col -> "\ESC[1m" <> renderColorByDepth depth col role <> txt <> "\ESC[0m"
           Nothing  -> "\ESC[1m" <> semanticRoleToAnsi16 role <> txt <> "\ESC[0m"

fmtDurMs :: Int64 -> Text
fmtDurMs ms
  | ms < 1000 = T.pack (show ms) <> "ms"
  | otherwise =
      let secs = fromIntegral ms / 1000.0 :: Double
          rounded = (fromIntegral (round (secs * 10.0) :: Int) / 10.0) :: Double
      in T.pack (show rounded) <> "s"

renderCompactZen :: TerminalCaps -> Theme -> DashboardOptions -> BuildFinality -> BuildModel -> Text
renderCompactZen caps theme opts finality model =
  let counts = countModulesByStatus model
      doneC = Map.findWithDefault 0 "done" counts
      failC = Map.findWithDefault 0 "failed" counts
      totC = sum (Map.elems counts)
      durTxt = case (doWallNs opts, doElapsedNs opts) of
        (Just w, _) -> " · " <> fmtDurMs (roundTo10ms w)
        (_, Just e) -> " · " <> fmtDurMs (roundTo10ms e)
        _           -> ""
      failTxt = if failC > 0 then " · " <> T.pack (show failC) <> " failed" else ""
  in paintBoldDash caps theme RoleChromeAccent "buildr"
       <> " " <> finalityLabel finality
       <> " " <> T.pack (show doneC) <> "/" <> T.pack (show totC)
       <> failTxt <> durTxt

padRightCells :: Int -> Text -> Text
padRightCells target txt =
  let w = visibleWidth txt
  in if w >= target then txt else txt <> T.replicate (target - w) " "

padLeftCells :: Int -> Text -> Text
padLeftCells target txt =
  let w = visibleWidth txt
  in if w >= target then txt else T.replicate (target - w) " " <> txt

formatColumns :: Int -> Text -> Text -> Text -> Text
formatColumns hierW left stage time =
  let l = truncateToCols hierW left
      s = truncateToCols 18 stage
      t = truncateToCols 10 time
  in padRightCells hierW l <> " " <> padRightCells 18 s <> " " <> padLeftCells 10 t

renderIdentityLine :: TerminalCaps -> Theme -> DashboardProjection -> BuildModel -> Text
renderIdentityLine caps theme proj model =
  let status = finalityLabel (dpFinality proj)
      role = case dpFinality proj of
        FinalSuccess     -> RoleStateDone
        FinalFailure     -> RoleStateFailed
        FinalCancelled   -> RoleStateBlocked
        FinalInterrupted -> RoleStateOverrun
        FinalBuildrError -> RoleStateFailed
        FinalRunning     -> RoleStateCompiling
      meta = case bmStartedMeta model of
        Just sm -> " · GHC " <> bsmGhcVersion sm <> " · " <> bsmProfile sm
        Nothing -> ""
      modLabel
        | dpGraphComplete proj = T.pack (show (dpKnownModules proj)) <> " modules"
        | dpKnownModules proj > 0 = T.pack (show (dpKnownModules proj)) <> " known modules (partial)"
        | otherwise = "modules pending"
  in paintBoldDash caps theme RoleChromeAccent "buildr"
       <> " · " <> paintBoldDash caps theme role status
       <> " · " <> modLabel <> meta

renderMetricsLine :: TerminalCaps -> Theme -> DashboardProjection -> DashboardOptions -> Text
renderMetricsLine caps theme proj opts =
  let durPart = case (dpDurationLabel proj, dpDurationMs proj, dpDurationKind proj) of
        (Just lbl, Just ms, Just kind) ->
          [lbl <> ": " <> fmtDurMs ms <> " (" <> kind <> ")"]
        _ -> []
      overrunPart = case dpOverrunText proj of
        Just txt -> [paintRoleDash caps theme RoleStateOverrun txt]
        Nothing  -> []
      errPart = [T.pack (show (dpErrors proj)) <> " errors" | dpErrors proj > 0]
      warnPart = [T.pack (show (dpWarnings proj)) <> " warnings" | dpWarnings proj > 0]
      etaPart = case dpOverallEtaMs proj of
        Just eta -> ["~" <> fmtDurMs eta <> " est. remaining (" <> T.pack (show (doUsualSamples opts)) <> " samples)"]
        Nothing
          | dpRemainingTimed proj + dpRemainingUntimed proj > 0 ->
              [T.pack (show (dpRemainingTimed proj)) <> " timed · " <> T.pack (show (dpRemainingUntimed proj)) <> " untimed"]
          | otherwise -> []
      parts = durPart <> overrunPart <> errPart <> warnPart <> etaPart
  in if null parts then "awaiting observed timings" else T.intercalate " · " parts

renderTreeHeader :: TerminalCaps -> Theme -> Int -> Text
renderTreeHeader caps theme hierW =
  paintBoldDash caps theme RoleChromeTextStrong (formatColumns hierW "Package / Component / Module" "Stage" "Time")

renderFooterLine :: TerminalCaps -> Theme -> GlyphSet -> Int -> Text
renderFooterLine caps theme gs cols =
  let g s = stateGlyphForSet gs s
      wide =
        g VisDone <> " done  "
          <> g VisCompiling <> " compiling  "
          <> g VisFailed <> " failed  "
          <> g VisBlocked <> " blocked  "
          <> g VisSkipped <> " skipped  "
          <> g VisWaiting <> " waiting  "
          <> g VisNotReached <> " not reached"
      compact =
        g VisDone <> " done "
          <> g VisCompiling <> " compile "
          <> g VisFailed <> " fail "
          <> g VisBlocked <> " block "
          <> g VisSkipped <> " skip "
          <> g VisWaiting <> " wait "
          <> g VisNotReached <> " unreached"
      txt = if T.length (asciiFor gs wide) <= cols then wide else compact
  in paintRoleDash caps theme RoleChromeMutedStrong txt

compactAnalytics :: DashboardProjection -> [Text]
compactAnalytics proj =
  catMaybes [renderPhaseLine proj, renderCriticalPathLine proj]

fullAnalytics :: DashboardProjection -> DashboardOptions -> [Text]
fullAnalytics proj opts =
  catMaybes
    [ renderTopTimingsLine proj
    , renderPhaseLine proj
    , renderCriticalPathLine proj
    , Just ("slots: " <> T.pack (show (dpBusySlots proj)) <> "/" <> T.pack (show (dpTotalSlots proj)) <> " (observed)")
    , doComparisonLine opts
    ]

renderTopTimingsLine :: DashboardProjection -> Maybe Text
renderTopTimingsLine proj = case dpTopTimings proj of
  [] -> Nothing
  xs ->
    let items = [ sanPlain (unModuleName mn) <> " " <> fmtDurMs ms | ((_, mn), ms) <- xs ]
        more = if dpOmittedTimings proj > 0
                 then ["+" <> T.pack (show (dpOmittedTimings proj)) <> " others"]
                 else []
    in Just ("top timings: " <> T.intercalate " · " (items <> more))

renderPhaseLine :: DashboardProjection -> Maybe Text
renderPhaseLine proj = case dpPhases proj of
  [] -> Nothing
  xs ->
    let parts = [ psLabel p <> " " <> T.pack (show (psPercent p)) <> "%" | p <- xs ]
    in Just ("reported compiler phase work: " <> T.intercalate " · " parts)

renderCriticalPathLine :: DashboardProjection -> Maybe Text
renderCriticalPathLine proj = case dpCriticalPath proj of
  CpEmpty -> Nothing
  CpCyclic -> Just "dependency graph cyclic; critical path unavailable"
  CpNoEdges (Just ((_, mn), ms)) ->
    Just ("longest measured module: " <> sanPlain (unModuleName mn) <> " " <> fmtDurMs ms)
  CpNoEdges Nothing ->
    Just "longest measured module: unavailable"
  CpPath (CriticalPathInfo dur _ partial incomplete estN) ->
    let prefix = if estN > 0 then "~" else ""
        quals = catMaybes
          [ if partial then Just "partial graph" else Nothing
          , if incomplete then Just "incomplete timings" else Nothing
          , if estN > 0 then Just (T.pack (show estN) <> " est. nodes") else Nothing
          ]
        qualTxt = if null quals then "" else " (" <> T.intercalate ", " quals <> ")"
        label = if partial then "known dependency path >= " else "dependency path "
    in Just (label <> prefix <> fmtDurMs dur <> qualTxt)

-- | Package group duration: max(finish) - min(start) ONLY when all units have both timestamps.
packageGroupDurationMs :: [UnitInfo] -> Maybe Int64
packageGroupDurationMs units = do
  us       <- NE.nonEmpty units
  starts   <- traverse uiStartedNs us
  finishes <- traverse uiFinishedNs us
  let lo = F1.minimum starts
      hi = F1.maximum finishes
  if hi >= lo then Just (roundTo10ms (hi - lo)) else Nothing

unitDurationMs :: UnitInfo -> Maybe Int64
unitDurationMs u = case (uiStartedNs u, uiFinishedNs u) of
  (Just s, Just f) | f >= s -> Just (roundTo10ms (f - s))
  _ -> Nothing

buildHierarchyRows
  :: TerminalCaps
  -> Theme
  -> DashboardOptions
  -> DashboardProjection
  -> BuildModel
  -> Int
  -> Bool
  -> [HierRow]
buildHierarchyRows caps theme opts _proj model hierW showVersion =
  let gs = tcGlyphSet caps
      recentRank = Map.fromList (zip (bmRecentDone model) [0 :: Int ..])
      unitList = Map.elems (bmUnits model)
      isInactivePlanned u = case uiStatus u of
        UnitPlanned -> Map.null (uiModules u)
        _           -> False
      (inactiveUnits, activeUnits) = partition isInactivePlanned unitList
      shownUnits = if null activeUnits then unitList else activeUnits
      foldedDepsRow =
        [ HierRow False
            (formatColumns hierW
              (paintRoleDash caps theme RoleChromeMuted
                (stateGlyphForSet gs VisFolded <> " " <> T.pack (show (length inactiveUnits)) <> " dependencies planned/waiting"))
              "" "")
        | not (null inactiveUnits) && not (null activeUnits) ]
      pkgKey u =
        let ver = maybe "" puVersion (Map.lookup (uiId u) (doUnitMeta opts))
        in (uiPackage u, ver)
      compLabel u =
        sanPlain (maybe (unUnitId (uiId u)) puComponent (Map.lookup (uiId u) (doUnitMeta opts)))
      grouped = Map.toAscList (Map.fromListWith (<>) [ (pkgKey u, [u]) | u <- shownUnits ])

      renderPkg ((pkg, ver), us) =
        let sortedUs = sortOn (\u -> (compLabel u, uiId u)) us
            pkgTitle =
              if showVersion && not (T.null ver)
                then sanPlain (unPackageName pkg) <> "-" <> sanPlain ver
                else sanPlain (unPackageName pkg)
            pkgDur = maybe "" fmtDurMs (packageGroupDurationMs sortedUs)
            pkgStage = if any (\u -> case uiStatus u of UnitFailed _ _ -> True; _ -> False) sortedUs
                         then "failed"
                         else if any (\u -> case uiStatus u of UnitBuilding _ -> True; _ -> False) sortedUs
                                then "building"
                                else ""
            childRows = concatMap renderUnit sortedUs
            pkgPinned = any hrPinned childRows
            pkgRow = HierRow pkgPinned (formatColumns hierW (paintBoldDash caps theme RoleChromeTextStrong pkgTitle) pkgStage pkgDur)
        in pkgRow : childRows

      renderUnit u =
        let lbl = "  " <> compLabel u
            uDur = maybe "" fmtDurMs (unitDurationMs u)
            uStage = case uiStatus u of
              UnitPlanned       -> "planned"
              UnitBuilding _    -> "building"
              UnitCompleted _   -> "done"
              UnitFailed _ _    -> "failed"
              UnitStopped       -> "stopped"
            unitPinned = case uiStatus u of
              UnitBuilding _ -> True
              UnitFailed _ _ -> True
              _              -> False
            uRow = HierRow unitPinned (formatColumns hierW lbl uStage uDur)
            mods = Map.elems (uiModules u)
            (pinnedMods, foldedMods) = partitionMods recentRank (uiId u) mods
            modRows = map (renderMod (uiId u) gs) pinnedMods
            foldRow = renderFoldSummary gs foldedMods
        in uRow : modRows <> foldRow

      renderMod uid gset mi =
        let (vis, stageTxt, pinned) = modVisualAndStage model uid mi
            glyph = stateGlyphForSet gset vis
            nameTxt = "    " <> glyph <> " " <> sanPlain (unModuleName (miName mi))
            (mMs, _) = moduleMeasuredMs (bmClockNs model) mi
            tTxt = maybe "" fmtDurMs mMs
        in HierRow pinned (formatColumns hierW nameTxt stageTxt tTxt)

      renderFoldSummary gset ms
        | null ms = []
        | otherwise =
            let count st = length [ () | m <- ms, st (miStatus m) ]
                nDone = count (\case ModDone _ _ -> True; _ -> False)
                nSkip = count (\case ModSkipped _ -> True; _ -> False)
                nWait = count (\case ModPending -> True; _ -> False)
                nNotR = count (\case ModNotReached -> True; _ -> False)
                nUnk = length ms - (nDone + nSkip + nWait + nNotR)
                parts = catMaybes
                  [ if nDone > 0 then Just (T.pack (show nDone) <> " done") else Nothing
                  , if nSkip > 0 then Just (T.pack (show nSkip) <> " skipped") else Nothing
                  , if nWait > 0 then Just (T.pack (show nWait) <> " waiting") else Nothing
                  , if nNotR > 0 then Just (T.pack (show nNotR) <> " not reached") else Nothing
                  , if nUnk > 0 then Just (T.pack (show nUnk) <> " unknown") else Nothing
                  ]
                txt = "    " <> stateGlyphForSet gset VisFolded <> " " <> T.intercalate " · " parts
            in [HierRow False (formatColumns hierW txt "" "")]
  in concatMap renderPkg grouped <> foldedDepsRow

partitionMods :: Map (UnitId, ModuleName) Int -> UnitId -> [ModuleInfo] -> ([ModuleInfo], [ModuleInfo])
partitionMods recentRank uid mods =
  let sortKey m =
        let prio = case miStatus m of
              ModCompiling _ -> 0 :: Int
              ModFailed _    -> 1
              ModBlocked _   -> 2
              ModDone _ _    -> 3
              ModSkipped _   -> 4
              ModPending     -> 5
              ModNotReached  -> 6
            rec = fromMaybe maxBound (Map.lookup (uid, miName m) recentRank)
        in (prio, rec, miName m)
      sorted = sortOn sortKey mods
      isHardPinned m = case miStatus m of
        ModCompiling _ -> True
        ModFailed _    -> True
        ModBlocked _   -> True
        _              -> False
      hardPinned = filter isHardPinned sorted
      rest = filter (not . isHardPinned) sorted
      doneRest = [ m | m <- rest, case miStatus m of ModDone _ _ -> True; _ -> False ]
      (recentDone, olderDone) = splitAt 3 doneRest
      nonDoneRest = [ m | m <- rest, case miStatus m of ModDone _ _ -> False; _ -> True ]
      shown = sortOn sortKey (hardPinned <> recentDone)
      folded = olderDone <> nonDoneRest
  in (shown, folded)

modVisualAndStage :: BuildModel -> UnitId -> ModuleInfo -> (VisualState, Text, Bool)
modVisualAndStage model uid mi = case miStatus mi of
  ModCompiling _ ->
    let phase = fromMaybe "compiling" (Map.lookup (uid, miName mi) (bmLastPhase model))
    in (VisCompiling, phase, True)
  ModFailed n ->
    (VisFailed, "failed (" <> T.pack (show n) <> ")", True)
  ModBlocked b ->
    (VisBlocked, "blocked: " <> sanPlain (unModuleName b), True)
  ModDone _ _ ->
    (VisDone, "done", False)
  ModSkipped r ->
    (VisSkipped, if T.null r then "skipped" else sanPlain r, False)
  ModPending ->
    (VisWaiting, "waiting", False)
  ModNotReached ->
    (VisNotReached, "not reached", False)

sanPlain :: Text -> Text
sanPlain = unSafeText . sanitize StripAll
