-- |
-- Module      : Buildr.Analytics
-- Description : Single pure analytics engine computing every build metric once with provenance.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Computes a single 'BuildReport' from 'BuildModel' and external context
-- (plan metadata, history, captured source excerpts). All interactive views,
-- non-interactive text output, and summaries read from 'BuildReport' so
-- counts, timings, slowest module, critical path, and diagnostics can never
-- disagree across outputs.
--
-- Pure, total, stack-safe, and free of partial functions.
module Buildr.Analytics
  ( -- * Options & Input Snapshots
    AnalyticsOptions (..)
  , defaultAnalyticsOptions
  , SourceExcerpt (..)
  , DiagnosticKey
  , diagnosticIdentity
  , ModuleKey

    -- * Canonical Formatting Helpers
  , ghcCode
  , formatMsPrecise
  , formatPhaseTime
  , formatAllocBytes

    -- * Unified Report Types
  , BuildReport (..)
  , BuildCountsReport (..)
  , UnitReport (..)
  , ModuleReport (..)
  , ModuleStateView (..)
  , PhaseReport (..)
  , DiagnosticGroup (..)
  , CriticalPathStep (..)
  , CriticalPathReport (..)
  , SlowestModuleReport (..)

    -- * Computation
  , buildReport
  , moduleStateLabel
  , moduleStateGlyph
  , isModuleStateFailed
  ) where

import Buildr.Event
  ( BuildOutcome (..)
  , DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , GraphCoverage (..)
  , ModuleName (..)
  , PackageName (..)
  , PlanUnit (..)
  , SourceSpan (..)
  , UnitId (..)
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
  , bmFinality
  )
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.List (sortBy, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Composite module identity preserving owning unit.
type ModuleKey = (UnitId, ModuleName)

-- | Canonical diagnostic deduplication key: @(unit, file, startLine, startCol, endLine, endCol, code, message)@.
type DiagnosticKey = (Maybe UnitId, FilePath, Int, Int, Int, Int, Maybe Int, [Text])

-- | Extracts the canonical deduplication identity for a diagnostic record.
diagnosticIdentity :: DiagnosticRecord -> DiagnosticKey
diagnosticIdentity rec =
  let p = drPayload rec
      sp = diagSpan p
   in ( drUnit rec
      , spanFile sp
      , spanStartLine sp
      , spanStartCol sp
      , spanEndLine sp
      , spanEndCol sp
      , diagCode p
      , diagMessage p
      )

-- | Snapshot of source lines read on disk when a diagnostic arrived.
-- Always attributed as a source excerpt added by @buildr@; if the file could
-- not be read, 'seError' carries the explicit failure reason (never silent).
data SourceExcerpt = SourceExcerpt
  { sePath :: !FilePath
  , seStartLine :: !Int
  , seLines :: ![(Int, Text)]
  , seError :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

-- | External context supplied into 'buildReport'.
data AnalyticsOptions = AnalyticsOptions
  { aoWallNs :: !(Maybe Int64)
  , aoElapsedNs :: !(Maybe Int64)
  , aoUnitMeta :: !(Map UnitId PlanUnit)
  , aoModuleHistory :: !(Map ModuleKey [Int64])
  , aoBuildHistoryMs :: ![Int64]
  , aoUsualBuildMs :: !(Maybe Int64)
  , aoUsualBuildSamples :: !Int
  , aoComparisonLine :: !(Maybe Text)
  , aoSourceExcerpts :: !(Map DiagnosticKey SourceExcerpt)
  }
  deriving stock (Eq, Show)

-- | Empty default analytics options.
defaultAnalyticsOptions :: AnalyticsOptions
defaultAnalyticsOptions =
  AnalyticsOptions
    { aoWallNs = Nothing
    , aoElapsedNs = Nothing
    , aoUnitMeta = Map.empty
    , aoModuleHistory = Map.empty
    , aoBuildHistoryMs = []
    , aoUsualBuildMs = Nothing
    , aoUsualBuildSamples = 0
    , aoComparisonLine = Nothing
    , aoSourceExcerpts = Map.empty
    }

-- | Zero-padded canonical GHC error code (e.g. @GHC-06617@).
-- Rejects negative values safely instead of printing @GHC--1@.
ghcCode :: Int -> Text
ghcCode c
  | c < 0 = "GHC-unknown"
  | otherwise = "GHC-" <> T.justifyRight 5 '0' (T.pack (show c))

-- | Concise honest duration formatter preserving sub-millisecond/small values.
formatMsPrecise :: Int64 -> Text
formatMsPrecise ms
  | ms < 0 = "—"
  | ms == 0 = "<1ms"
  | ms < 1000 = T.pack (show ms) <> "ms"
  | ms < 60_000 =
      let whole = ms `div` 1000
          tenths = (ms `mod` 1000) `div` 100
       in T.pack (show whole) <> "." <> T.pack (show tenths) <> "s"
  | otherwise =
      let totalSec = ms `div` 1000
          mins = totalSec `div` 60
          secs = totalSec `mod` 60
       in T.pack (show mins) <> "m" <> T.justifyRight 2 '0' (T.pack (show secs)) <> "s"

-- | Human-readable byte allocation formatter.
formatAllocBytes :: Int64 -> Text
formatAllocBytes b
  | b <= 0 = "0 B"
  | b < 1024 = T.pack (show b) <> " B"
  | b < 1024 * 1024 = T.pack (show (b `div` 1024)) <> " KB"
  | b < 1024 * 1024 * 1024 = T.pack (show (b `div` (1024 * 1024))) <> " MB"
  | otherwise =
      let gb = fromIntegral b / (1024 * 1024 * 1024 :: Double)
          whole = floor gb :: Int
          tenths = floor ((gb - fromIntegral whole) * 10) :: Int
       in T.pack (show whole) <> "." <> T.pack (show tenths) <> " GB"

-- | Unified module lifecycle state across every view and export.
data ModuleStateView
  = MsvPending
  | MsvCompiling !(Maybe Int64)
  | MsvCompiled
  | MsvUpToDate
  | MsvFailed !Int
  | MsvBlocked !ModuleName
  | MsvInterrupted
  | MsvNotReached
  | MsvSkipped !Text
  deriving stock (Eq, Show)

-- | Human-readable state label used uniformly everywhere.
moduleStateLabel :: ModuleStateView -> Text
moduleStateLabel = \case
  MsvPending -> "waiting"
  MsvCompiling _ -> "compiling"
  MsvCompiled -> "done"
  MsvUpToDate -> "up to date"
  MsvFailed _ -> "failed"
  MsvBlocked b -> "blocked by " <> unModuleName b
  MsvInterrupted -> "interrupted"
  MsvNotReached -> "not reached"
  MsvSkipped r -> if T.null r then "skipped" else "skipped (" <> r <> ")"

-- | Single consistent glyph per state (colour is never the sole carrier).
moduleStateGlyph :: ModuleStateView -> Text
moduleStateGlyph = \case
  MsvPending -> "○"
  MsvCompiling _ -> "◐"
  MsvCompiled -> "●"
  MsvUpToDate -> "◇"
  MsvFailed _ -> "✖"
  MsvBlocked _ -> "⊘"
  MsvInterrupted -> "◌"
  MsvNotReached -> "◌"
  MsvSkipped _ -> "◇"

-- | Whether a module state represents a compilation failure.
isModuleStateFailed :: ModuleStateView -> Bool
isModuleStateFailed = \case
  MsvFailed _ -> True
  _ -> False

-- | Formats a phase duration using microsecond precision when available and
-- sub-millisecond (e.g. @250µs@), otherwise delegating to 'formatMsPrecise'.
formatPhaseTime :: Int64 -> Maybe Int64 -> Text
formatPhaseTime _ (Just us)
  | us >= 0 && us < 1000 = T.pack (show us) <> "µs"
  | us >= 1000 = formatMsPrecise (us `div` 1000)
formatPhaseTime ms _ = formatMsPrecise ms

-- | Single compiler phase timing and allocation entry.
data PhaseReport = PhaseReport
  { prName :: !Text
  , prTimeMs :: !Int64
  , prTimeUs :: !(Maybe Int64)
  , prAllocBytes :: !Int64
  }
  deriving stock (Eq, Show)

-- | Deduplicated diagnostic record with repeat count and optional source excerpt.
data DiagnosticGroup = DiagnosticGroup
  { dgId :: !Int
  , dgUnit :: !(Maybe UnitId)
  , dgPayload :: !DiagnosticPayload
  , dgRepeatCount :: !Int
  , dgArrivalIndex :: !Int64
  , dgExcerpt :: !(Maybe SourceExcerpt)
  }
  deriving stock (Eq, Show)

-- | Analytics for one module. Observed wall time and reported phase work are
-- stored strictly separately and never substituted for one another.
data ModuleReport = ModuleReport
  { mrUnit :: !UnitId
  , mrName :: !ModuleName
  , mrSourcePath :: !FilePath
  , mrState :: !ModuleStateView
  , mrWallMs :: !(Maybe Int64)
  -- ^ Observed compile wall time (first Compiling to finish, or live elapsed)
  , mrWallIsLive :: !Bool
  , mrPhaseWorkMs :: !(Maybe Int64)
  -- ^ Reported sum of GHC phase times when present
  , mrAllocBytes :: !(Maybe Int64)
  , mrPhases :: ![PhaseReport]
  , mrLastPhase :: !(Maybe Text)
  , mrImports :: ![ModuleName]
  , mrImportedBy :: ![ModuleName]
  , mrDiagnostics :: ![DiagnosticGroup]
  , mrHistoryMs :: ![Int64]
  , mrEstimateMs :: !(Maybe Int64)
  , mrOnCriticalPath :: !Bool
  , mrBlocksCount :: !Int
  }
  deriving stock (Eq, Show)

-- | Analytics for one Cabal unit / component.
data UnitReport = UnitReport
  { urId :: !UnitId
  , urPackage :: !PackageName
  , urVersion :: !(Maybe Text)
  , urComponent :: !(Maybe Text)
  , urStatus :: !UnitStatus
  , urWallMs :: !(Maybe Int64)
  , urDependencies :: ![UnitId]
  , urRebuildReason :: !(Maybe Text)
  , urGraphComplete :: !Bool
  , urModules :: ![ModuleReport]
  }
  deriving stock (Eq, Show)

-- | Single step on the critical path.
data CriticalPathStep = CriticalPathStep
  { cpsUnit :: !UnitId
  , cpsModule :: !ModuleName
  , cpsWallMs :: !Int64
  }
  deriving stock (Eq, Show)

-- | Critical path computed strictly over measured module wall times.
-- Estimates never enter this calculation.
data CriticalPathReport
  = -- | steps, totalMs, isPartialGraph, droppedEdges
    CprChain ![CriticalPathStep] !Int64 !Bool !Int
  | CprSingle !CriticalPathStep !Bool
  | CprCyclic ![ModuleKey]
  | CprEmpty
  deriving stock (Eq, Show)

-- | Longest measured wall time of any finished module (including failed).
data SlowestModuleReport = SlowestModuleReport
  { smUnit :: !UnitId
  , smModule :: !ModuleName
  , smWallMs :: !Int64
  , smPhaseWorkMs :: !(Maybe Int64)
  }
  deriving stock (Eq, Show)

-- | Canonical module count equation used across every output.
data BuildCountsReport = BuildCountsReport
  { bcTotal :: !Int
  , bcCompiled :: !Int
  , bcUpToDate :: !Int
  , bcFailed :: !Int
  , bcBlocked :: !Int
  , bcInterrupted :: !Int
  , bcNotReached :: !Int
  , bcSkipped :: !Int
  , bcCompiling :: !Int
  , bcPending :: !Int
  }
  deriving stock (Eq, Show)

-- | Complete single-source analytical report for a build.
data BuildReport = BuildReport
  { brFinality :: !BuildFinality
  , brOutcome :: !(Maybe BuildOutcome)
  , brWallMs :: !(Maybe Int64)
  , brWallIsLive :: !Bool
  , brGhcVersion :: !(Maybe Text)
  , brCabalVersion :: !(Maybe Text)
  , brProfile :: !(Maybe Text)
  , brTotalSlots :: !Int
  , brBusyModules :: !Int
  , brCounts :: !BuildCountsReport
  , brUnits :: ![UnitReport]
  , brDiagnostics :: ![DiagnosticGroup]
  , brErrorCount :: !Int
  , brWarningCount :: !Int
  , brCriticalPath :: !CriticalPathReport
  , brSlowestModule :: !(Maybe SlowestModuleReport)
  , brPhaseTotals :: ![PhaseReport]
  , brBuildHistoryMs :: ![Int64]
  , brUsualBuildMs :: !(Maybe Int64)
  , brUsualBuildSamples :: !Int
  , brComparisonLine :: !(Maybe Text)
  , brGraphComplete :: !Bool
  , brLinking :: ![(UnitId, Text)]
  , brCabalLogs :: ![Text]
  , brAnomalies :: ![Text]
  , brUnresolvedUnits :: ![(UnitId, Int)]
  }
  deriving stock (Eq, Show)

-- | Total maximum helper returning 'Nothing' on empty input.
maximumOn :: (Ord b) => (a -> b) -> [a] -> Maybe a
maximumOn _ [] = Nothing
maximumOn f (x : xs) = Just (foldl' step x xs)
 where
  step best cur = if f cur > f best then cur else best

-- | Computes a deterministic Kahn topological order and dropped edge count.
-- Uses 'Set.notMember' so cycle detection stays O(V log V).
mkTopoAnalytics :: (Ord a) => [a] -> [(a, a)] -> Either [a] ([a], Map a [a], Int)
mkTopoAnalytics rawNodes rawEdges =
  let nodeSet = Set.fromList rawNodes
      nodes = Set.toAscList nodeSet
      (validSet, dropped) = foldl' classify (Set.empty, 0 :: Int) rawEdges
      classify (seen, d) e@(u, v)
        | u == v || Set.notMember u nodeSet || Set.notMember v nodeSet = (seen, d + 1)
        | Set.member e seen = (seen, d + 1)
        | otherwise = (Set.insert e seen, d)
      edges = Set.toAscList validSet
      adj = Map.fromListWith (flip (<>)) [(u, [v]) | (u, v) <- edges]
      predsMap = Map.fromListWith (flip (<>)) [(v, [u]) | (u, v) <- edges]
      inDeg0 =
        Map.fromListWith
          (+)
          ([(n, 0 :: Int) | n <- nodes] <> [(v, 1) | (_, v) <- edges])
      ready0 = Set.fromList [n | (n, d) <- Map.toList inDeg0, d == 0]
      go acc deg ready
        | Set.null ready = reverse acc
        | otherwise =
            let (cur, rest0) = Set.deleteFindMin ready
                nbrs = Map.findWithDefault [] cur adj
                (deg', ready') = foldl' dec (deg, rest0) nbrs
             in go (cur : acc) deg' ready'
      dec (deg, rq) v =
        let d' = Map.findWithDefault 0 v deg - 1
            rq' = if d' == 0 then Set.insert v rq else rq
         in (Map.insert v d' deg, rq')
      order = go [] inDeg0 ready0
      orderSet = Set.fromList order
   in if length order /= Set.size nodeSet
        then Left [n | n <- nodes, Set.notMember n orderSet]
        else Right (order, predsMap, dropped)

-- | Deduplicates diagnostics using canonical identity @(unit, span, code, message)@
-- in O(n log n), counting repeats instead of hiding them.
groupDiagnostics :: Map DiagnosticKey SourceExcerpt -> [DiagnosticRecord] -> [DiagnosticGroup]
groupDiagnostics excerpts recs =
  let sorted = sortOn drArrivalIndex recs
      step (seen, nextId, revAcc) rec =
        let k = diagnosticIdentity rec
         in case Map.lookup k seen of
              Just idx ->
                let seen' = seen
                    revAcc' = map (\g -> if dgId g == idx then g{dgRepeatCount = dgRepeatCount g + 1} else g) revAcc
                 in (seen', nextId, revAcc')
              Nothing ->
                let grp =
                      DiagnosticGroup
                        { dgId = nextId
                        , dgUnit = drUnit rec
                        , dgPayload = drPayload rec
                        , dgRepeatCount = 1
                        , dgArrivalIndex = drArrivalIndex rec
                        , dgExcerpt = Map.lookup k excerpts
                        }
                 in (Map.insert k nextId seen, nextId + 1, grp : revAcc)
      (_, _, revGroups) = foldl' step (Map.empty, 1 :: Int, []) sorted
   in reverse revGroups

-- | Computes transitive dependent count per module inside each unit.
-- Maps keys to compact @Int@ IDs and runs reverse-topological @IntSet@ DP on
-- DAGs (word-level bitwise union, orders of magnitude faster than per-node
-- @Set ModuleKey@ BFS); falls back to BFS only when cycles exist.
computeBlockedCounts :: [(ModuleKey, [ModuleKey])] -> Map ModuleKey Int
computeBlockedCounts revEdges =
  let revAdj = Map.fromListWith (<>) revEdges
      keys = Set.toAscList (Set.fromList (Map.keys revAdj <> concat (Map.elems revAdj)))
      n = length keys
      keyToId = Map.fromList (zip keys [0 .. n - 1])
      adjInt =
        IM.fromList
          [ (i, [j | tgt <- Map.findWithDefault [] k revAdj, Just j <- [Map.lookup tgt keyToId]])
          | (i, k) <- zip [0 .. n - 1] keys
          ]
      outDeg0 = IM.fromList [(i, length (IM.findWithDefault [] i adjInt)) | i <- [0 .. n - 1]]
      -- Forward adjacency (dependent -> deps) so Kahn propagates from leaves up to roots.
      fwdInt = IM.fromListWith (<>) [(j, [i]) | (i, js) <- IM.toList adjInt, j <- js]
      ready0 = [i | (i, d) <- IM.toList outDeg0, d == 0]
      kahn acc _ [] = reverse acc
      kahn acc deg (q : qs) =
        let (deg', nextReady) =
              foldl'
                ( \(dg, nr) p ->
                    let d' = IM.findWithDefault 0 p dg - 1
                     in (IM.insert p d' dg, if d' == 0 then p : nr else nr)
                )
                (deg, qs)
                (IM.findWithDefault [] q fwdInt)
         in kahn (q : acc) deg' nextReady
      revOrder = kahn [] outDeg0 ready0
      bfsCount start =
        let go visited Empty = IS.size visited - 1
            go visited (q :<| qs) =
              let nexts = [v | v <- IM.findWithDefault [] q adjInt, not (IS.member v visited)]
                  visited' = foldl' (flip IS.insert) visited nexts
               in go visited' (qs <> Seq.fromList nexts)
         in go (IS.singleton start) (Seq.singleton start)
   in if length revOrder == n
        then
          let descMap =
                foldl'
                  ( \dm u ->
                      let children = IM.findWithDefault [] u adjInt
                          ds = IS.unions [IS.insert v (IM.findWithDefault IS.empty v dm) | v <- children]
                       in IM.insert u ds dm
                  )
                  IM.empty
                  revOrder
           in Map.fromList
                [ (k, IS.size (IM.findWithDefault IS.empty i descMap))
                | (i, k) <- zip [0 .. n - 1] keys
                , Map.member k revAdj
                ]
        else
          Map.fromList
            [ (k, max 0 (bfsCount i))
            | (i, k) <- zip [0 .. n - 1] keys
            , Map.member k revAdj
            ]

-- | Derives honest 'ModuleStateView' keeping unit outcome consistent.
-- Pending modules in a successfully completed unit become 'MsvUpToDate'.
-- Compiling modules in a failed/cancelled unit become 'MsvInterrupted'.
deriveModuleState :: UnitStatus -> Maybe BuildOutcome -> ModuleInfo -> ModuleStateView
deriveModuleState uStat bOut mi = case miStatus mi of
  ModPending -> case uStat of
    UnitCompleted 0 -> MsvUpToDate
    _ | bOut == Just BuildSuccess -> MsvUpToDate
    _ -> MsvPending
  ModCompiling s -> case uStat of
    UnitFailed _ _ -> MsvInterrupted
    UnitStopped -> MsvInterrupted
    _ | Just out <- bOut, out /= BuildSuccess -> MsvInterrupted
    _ -> MsvCompiling (if s > 0 then Just s else miStartNs mi)
  ModDone _ _ -> MsvCompiled
  ModSkipped r -> MsvSkipped r
  ModFailed n -> MsvFailed n
  ModBlocked b -> MsvBlocked b
  ModInterrupted -> MsvInterrupted
  ModNotReached -> MsvNotReached

-- | Computes observed wall time in ms for a module (strictly distinct from phase work).
moduleWallMs :: Int64 -> ModuleInfo -> (Maybe Int64, Bool)
moduleWallMs clockNs mi = case miStatus mi of
  ModDone d _ ->
    case (miStartNs mi, miTiming mi) of
      (_, Just t)
        | mtDurationKind t == DurationElapsed
        , Just ms <- mtDurationMs t
        , ms >= 0 ->
            (Just ms, False)
      _ | d >= 0 -> (Just d, False)
      _ -> (Nothing, False)
  ModCompiling s ->
    let mStart = miStartNs mi <|> (if s > 0 then Just s else Nothing)
     in case mStart of
          Just st | clockNs >= st -> (Just ((clockNs - st) `div` 1_000_000), True)
          _ -> (Nothing, True)
  _ -> (Nothing, False)
 where
  (<|>) (Just a) _ = Just a
  (<|>) Nothing b = b

-- | Computes reported sum of GHC phase times in ms (strictly distinct from wall time).
modulePhaseWorkMs :: ModuleInfo -> Maybe Int64
modulePhaseWorkMs mi
  | Map.null (miPhases mi) = Nothing
  | otherwise = Just (sum (map fst (Map.elems (miPhases mi))))

-- | Computes median of positive samples for display alongside module history.
historyMedian :: [Int64] -> Maybe Int64
historyMedian samples =
  let pos = sortOn id (filter (> 0) samples)
      n = length pos
   in if n == 0
        then Nothing
        else case drop ((n - 1) `div` 2) pos of
          (x : _) -> Just x
          [] -> Nothing

-- | Computes the single canonical 'BuildReport' from 'AnalyticsOptions' and 'BuildModel'.
buildReport :: AnalyticsOptions -> BuildModel -> BuildReport
buildReport opts model =
  let finality = bmFinality model
      bOut = case finality of
        FinalSuccess -> Just BuildSuccess
        FinalFailure -> Just BuildFailed
        FinalCancelled -> Just BuildCancelled
        _ -> Nothing
      clockNs = bmClockNs model
      (wallMs, wallLive) = case aoWallNs opts of
        Just w | w >= 0 -> (Just (w `div` 1_000_000), False)
        _ -> case aoElapsedNs opts of
          Just e | e >= 0 -> (Just (e `div` 1_000_000), finality == FinalRunning)
          _ -> if clockNs > 0 then (Just (clockNs `div` 1_000_000), finality == FinalRunning) else (Nothing, False)
      diagGroups = groupDiagnostics (aoSourceExcerpts opts) (bmDiagnosticRecords model)
      diagsByMod =
        Map.fromListWith
          (<>)
          [ ((uid, ModuleName modName), [g])
          | g <- diagGroups
          , let fp = spanFile (diagSpan (dgPayload g))
          , Just uid <- [dgUnit g]
          , modName <- moduleNamesForPath model uid fp
          ]
      allUnits = sortOn uiId (Map.elems (bmUnits model))
      allModsRaw =
        [ ((uiId u, miName mi), (u, mi))
        | u <- allUnits
        , mi <- Map.elems (uiModules u)
        ]
      modKeySet = Set.fromList (map fst allModsRaw)
      -- All intra-unit dependency edges (including missing targets) so critical path
      -- detects dangling edges and flags partial graphs honestly.
      allDepEdges =
        [ ((uiId u, dep), (uiId u, miName mi))
        | u <- allUnits
        , mi <- Map.elems (uiModules u)
        , dep <- Set.toList (miDependencies mi)
        ]
      -- Directed edges (dep -> dependent) across known local modules (intra-unit)
      rawEdges = [e | e@(srcK, _) <- allDepEdges, Set.member srcK modKeySet]
      importersByKey = Map.fromListWith (<>) [(dep, [snd tgt]) | (dep, tgt) <- rawEdges]
      blockedCounts = computeBlockedCounts [(dep, [tgt]) | (dep, tgt) <- rawEdges]
      measuredWallMap =
        Map.fromList
          [ (k, w)
          | (k, (_, mi)) <- allModsRaw
          , isFinishedForAnalytics mi
          , Just w <- [fst (moduleWallMs clockNs mi)]
          , w >= 0
          ]
      graphComplete =
        not (Map.null (bmGraphCoverage model))
          && all (== GraphComplete) (Map.elems (bmGraphCoverage model))
      critReport = computeCriticalPath (not graphComplete) (map fst allModsRaw) allDepEdges measuredWallMap
      critSet = case critReport of
        CprChain steps _ _ _ -> Set.fromList [(cpsUnit s, cpsModule s) | s <- steps]
        CprSingle s _ -> Set.singleton (cpsUnit s, cpsModule s)
        _ -> Set.empty
      unitReports = map (buildUnitReport diagGroups diagsByMod importersByKey blockedCounts critSet clockNs bOut opts model) allUnits
      allModReports = concatMap urModules unitReports
      counts = countFromModules allModReports
      errCount = length [() | g <- diagGroups, diagSeverity (dgPayload g) == SeverityError]
      warnCount = length [() | g <- diagGroups, diagSeverity (dgPayload g) == SeverityWarning]
      slowest = computeSlowest allModReports
      phaseTotals = computePhaseTotals allModReports
      busyMods = length [() | mr <- allModReports, case mrState mr of MsvCompiling _ -> True; _ -> False]
      meta = bmStartedMeta model
   in BuildReport
        { brFinality = finality
        , brOutcome = bOut
        , brWallMs = wallMs
        , brWallIsLive = wallLive
        , brGhcVersion = bsmGhcVersion <$> meta
        , brCabalVersion = bsmCabalVersion <$> meta
        , brProfile = bsmProfile <$> meta
        , brTotalSlots = max 1 (bmTotalSlots model)
        , brBusyModules = busyMods
        , brCounts = counts
        , brUnits = unitReports
        , brDiagnostics = diagGroups
        , brErrorCount = errCount
        , brWarningCount = warnCount
        , brCriticalPath = critReport
        , brSlowestModule = slowest
        , brPhaseTotals = phaseTotals
        , brBuildHistoryMs = aoBuildHistoryMs opts
        , brUsualBuildMs = aoUsualBuildMs opts
        , brUsualBuildSamples = aoUsualBuildSamples opts
        , brComparisonLine = aoComparisonLine opts
        , brGraphComplete = graphComplete
        , brLinking = Map.toAscList (bmLinking model)
        , brCabalLogs = reverse (bmCabalLogs model)
        , brAnomalies = reverse (bmAnomalies model)
        , brUnresolvedUnits = Map.toAscList (bmUnresolved model)
        }

isFinishedForAnalytics :: ModuleInfo -> Bool
isFinishedForAnalytics mi = case miStatus mi of
  ModDone _ _ -> True
  ModFailed _ -> True
  _ -> False

moduleNamesForPath :: BuildModel -> UnitId -> FilePath -> [Text]
moduleNamesForPath model uid fp = case Map.lookup uid (bmUnits model) of
  Nothing -> []
  Just u ->
    [ unModuleName (miName mi)
    | not (null fp)
    , mi <- Map.elems (uiModules u)
    , not (null (miSourcePath mi))
    , miSourcePath mi == fp
    ]

buildUnitReport ::
  [DiagnosticGroup] ->
  Map ModuleKey [DiagnosticGroup] ->
  Map ModuleKey [ModuleName] ->
  Map ModuleKey Int ->
  Set ModuleKey ->
  Int64 ->
  Maybe BuildOutcome ->
  AnalyticsOptions ->
  BuildModel ->
  UnitInfo ->
  UnitReport
buildUnitReport allDiags diagsByMod importersByKey blockedCounts critSet clockNs bOut opts model u =
  let uid = uiId u
      mPlan = Map.lookup uid (aoUnitMeta opts)
      rawMods = Map.elems (uiModules u)
      modKeys = map miName rawMods
      modEdges =
        [ (dep, miName mi)
        | mi <- rawMods
        , dep <- Set.toList (miDependencies mi)
        , Map.member dep (uiModules u)
        ]
      -- Order modules stably: topological order when acyclic, else alphabetical by name
      orderedNames = case mkTopoAnalytics modKeys modEdges of
        Right (ord, _, _) -> ord
        Left _ -> sortOn id modKeys
      orderedMods = mapMaybe (`Map.lookup` uiModules u) orderedNames
      uWallMs = case (uiStartedNs u, uiFinishedNs u) of
        (Just s, Just e) | e >= s -> Just ((e - s) `div` 1_000_000)
        (Just s, Nothing) | clockNs >= s -> Just ((clockNs - s) `div` 1_000_000)
        _ -> Nothing
      uDiags = [g | g <- allDiags, dgUnit g == Just uid]
      mkModReport mi =
        let key = (uid, miName mi)
            (wMs, wLive) = moduleWallMs clockNs mi
            pMs = modulePhaseWorkMs mi
            alloc = case miStatus mi of
              ModDone _ a | a > 0 -> Just a
              _ ->
                let phAlloc = sum (map snd (Map.elems (miPhases mi)))
                 in if phAlloc > 0 then Just phAlloc else Nothing
            phases =
              sortBy
                (\a b -> compare (Down (prTimeMs a), prName a) (Down (prTimeMs b), prName b))
                [PhaseReport nm ms (Map.lookup nm (miPhasesUs mi)) al | (nm, (ms, al)) <- Map.toList (miPhases mi)]
            hist = Map.findWithDefault [] key (aoModuleHistory opts)
            pathDiags = Map.findWithDefault [] key diagsByMod
            -- Fall back to unit diagnostics whose file matches the module name segment if path wasn't recorded
            fallbackDiags =
              if null pathDiags
                then [g | g <- uDiags, T.replace "." "/" (unModuleName (miName mi)) `T.isInfixOf` T.pack (spanFile (diagSpan (dgPayload g)))]
                else pathDiags
         in ModuleReport
              { mrUnit = uid
              , mrName = miName mi
              , mrSourcePath = miSourcePath mi
              , mrState = deriveModuleState (uiStatus u) bOut mi
              , mrWallMs = wMs
              , mrWallIsLive = wLive
              , mrPhaseWorkMs = pMs
              , mrAllocBytes = alloc
              , mrPhases = phases
              , mrLastPhase = Map.lookup key (bmLastPhase model)
              , mrImports = Set.toAscList (miDependencies mi)
              , mrImportedBy = Set.toAscList (Set.fromList (Map.findWithDefault [] key importersByKey))
              , mrDiagnostics = sortOn dgArrivalIndex fallbackDiags
              , mrHistoryMs = hist
              , mrEstimateMs = historyMedian hist
              , mrOnCriticalPath = Set.member key critSet
              , mrBlocksCount = Map.findWithDefault 0 key blockedCounts
              }
      uComplete = Map.lookup uid (bmGraphCoverage model) == Just GraphComplete
   in UnitReport
        { urId = uid
        , urPackage = uiPackage u
        , urVersion = puVersion <$> mPlan
        , urComponent = puComponent <$> mPlan
        , urStatus = uiStatus u
        , urWallMs = uWallMs
        , urDependencies = Map.findWithDefault [] uid (bmUnitDeps model)
        , urRebuildReason = mPlan >>= puRebuildReason
        , urGraphComplete = uComplete
        , urModules = map mkModReport orderedMods
        }

computeCriticalPath :: Bool -> [ModuleKey] -> [(ModuleKey, ModuleKey)] -> Map ModuleKey Int64 -> CriticalPathReport
computeCriticalPath isPartial nodes edges wallMap
  | null edges =
      case maximumOn snd (Map.toList wallMap) of
        Just ((u, m), w) -> CprSingle (CriticalPathStep u m w) isPartial
        Nothing -> CprEmpty
  | otherwise = case mkTopoAnalytics nodes edges of
      Left cyc -> CprCyclic cyc
      Right (order, predsMap, dropped)
        | Map.null wallMap -> CprEmpty
        | otherwise ->
            let step acc k =
                  let w = Map.findWithDefault 0 k wallMap
                      cands =
                        [ (tot, Just p)
                        | p <- Map.findWithDefault [] k predsMap
                        , Just (tot, _) <- [Map.lookup p acc]
                        ]
                      (bestPre, bestPrev) = fromMaybe (0, Nothing) (maximumOn fst cands)
                   in Map.insert k (bestPre + w, bestPrev) acc
                dp = foldl' step Map.empty order
                walk k acc = case Map.lookup k dp of
                  Just (_, Just p) -> walk p (k : acc)
                  _ -> k : acc
                measuredEntries = [(k, v) | (k, v) <- Map.toList dp, Map.member k wallMap]
             in case maximumOn (fst . snd) measuredEntries of
                  Nothing -> CprEmpty
                  Just (endK, (totalW, _)) ->
                    -- Keep intermediate unmeasured nodes (weight 0) so the chain stays
                    -- a real unbroken dependency path; trim only leading unmeasured prefix.
                    let trimmed = dropWhile (`Map.notMember` wallMap) (walk endK [])
                        steps =
                          [ CriticalPathStep u m (Map.findWithDefault 0 (u, m) wallMap)
                          | (u, m) <- trimmed
                          ]
                     in case steps of
                          [] -> CprEmpty
                          [single] -> CprSingle single (isPartial || dropped > 0)
                          _ -> CprChain steps totalW (isPartial || dropped > 0) dropped

computeSlowest :: [ModuleReport] -> Maybe SlowestModuleReport
computeSlowest mods =
  let candidates =
        [ (mr, w)
        | mr <- mods
        , not (mrWallIsLive mr)
        , case mrState mr of
            MsvCompiled -> True
            MsvFailed _ -> True
            _ -> False
        , Just w <- [mrWallMs mr]
        ]
   in case maximumOn snd candidates of
        Nothing -> Nothing
        Just (mr, w) ->
          Just
            SlowestModuleReport
              { smUnit = mrUnit mr
              , smModule = mrName mr
              , smWallMs = w
              , smPhaseWorkMs = mrPhaseWorkMs mr
              }

computePhaseTotals :: [ModuleReport] -> [PhaseReport]
computePhaseTotals mods =
  let agg =
        Map.fromListWith
          (\(t1, u1, a1) (t2, u2, a2) -> (t1 + t2, liftA2 (+) u1 u2, a1 + a2))
          [ (prName pr, (prTimeMs pr, prTimeUs pr, prAllocBytes pr))
          | mr <- mods
          , pr <- mrPhases mr
          ]
   in sortBy
        (\a b -> compare (Down (prTimeMs a), prName a) (Down (prTimeMs b), prName b))
        [PhaseReport nm t u a | (nm, (t, u, a)) <- Map.toList agg]

countFromModules :: [ModuleReport] -> BuildCountsReport
countFromModules =
  foldl'
    step
    (BuildCountsReport 0 0 0 0 0 0 0 0 0 0)
 where
  step c mr =
    let c' = c{bcTotal = bcTotal c + 1}
     in case mrState mr of
          MsvPending -> c'{bcPending = bcPending c' + 1}
          MsvCompiling _ -> c'{bcCompiling = bcCompiling c' + 1}
          MsvCompiled -> c'{bcCompiled = bcCompiled c' + 1}
          MsvUpToDate -> c'{bcUpToDate = bcUpToDate c' + 1}
          MsvFailed _ -> c'{bcFailed = bcFailed c' + 1}
          MsvBlocked _ -> c'{bcBlocked = bcBlocked c' + 1}
          MsvInterrupted -> c'{bcInterrupted = bcInterrupted c' + 1}
          MsvNotReached -> c'{bcNotReached = bcNotReached c' + 1}
          MsvSkipped _ -> c'{bcSkipped = bcSkipped c' + 1}
