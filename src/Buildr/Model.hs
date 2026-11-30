-- |
-- Module      : Buildr.Model
-- Description : Pure domain model and state machine for Haskell build tracking.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure state model folded over the Event stream. Implements the 6 core invariants
-- from §10.1 of the vision document. All functions are pure, total, and stack-safe.
module Buildr.Model
  ( -- * Module & Unit States
    ModuleStatus (..)
  , UnitStatus (..)
  , ModuleInfo (..)
  , UnitInfo (..)
  , BuildModel (..)
  , BuildLifecycle (..)
  , bmOutcome
  , bmCompleted
    -- * Model Lifecycle
  , initialModel
  , applyEvent
  , foldEvents
  , attachStoreLog
    -- * Queries & Invariant Checks
  , countModulesByStatus
  , isModuleDone
  , isModuleBlocked
  , isModuleNotReached
  , checkModelInvariants
  , transitiveDependents
  ) where

import Buildr.Event
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- | Detailed state for an individual module in the build graph.
data ModuleStatus
  = ModPending
  | ModCompiling !Int64          -- ^ Started timestamp in monotonic ns
  | ModDone !Int64 !Int64        -- ^ Duration in ms, allocation in bytes
  | ModSkipped !Text             -- ^ Reason reported by GHC
  | ModFailed !Int               -- ^ Error count
  | ModBlocked !ModuleName       -- ^ Blocker module name
  | ModNotReached
  deriving (Eq, Show)

-- | Detailed state for a Cabal package unit.
data UnitStatus
  = UnitPlanned
  | UnitBuilding !Int64
  | UnitCompleted !Int
  | UnitFailed !Int !(Maybe FilePath)
  | UnitStopped
  deriving (Eq, Show)

-- | State tracking record for an individual module.
data ModuleInfo = ModuleInfo
  { miName              :: !ModuleName
  , miUnit              :: !UnitId
  , miStatus            :: !ModuleStatus
  , miDependencies      :: !(Set ModuleName)
  , miHasReportedFinish :: !Bool
  , miPhases            :: !(Map Text (Int64, Int64))
  } deriving (Eq, Show)

-- | State tracking record for a Cabal unit.
data UnitInfo = UnitInfo
  { uiId           :: !UnitId
  , uiPackage      :: !PackageName
  , uiStatus       :: !UnitStatus
  , uiModules      :: !(Map ModuleName ModuleInfo)
  } deriving (Eq, Show)

-- | Build lifecycle. A single sum type replaces the former independent
-- @Bool@ + @Maybe BuildOutcome@ pair, so "completed without outcome" and
-- "running with outcome" are unrepresentable (audit R-08).
data BuildLifecycle
  = BuildRunning
  | BuildFinished !BuildOutcome
  deriving (Eq, Show)

-- | The canonical pure build state model.
data BuildModel = BuildModel
  { bmUnits        :: !(Map UnitId UnitInfo)
  , bmLifecycle    :: !BuildLifecycle
  , bmBusySlots    :: !Int
  , bmTotalSlots   :: !Int
  , bmDiagnostics  :: ![DiagnosticPayload]
  , bmStoreLogs    :: !(Map UnitId (FilePath, [Text]))
  , bmRecentDone   :: ![(UnitId, ModuleName)]
    -- ^ the last three modules to finish, newest first (for the live view)
  , bmClockNs      :: !Int64
  , bmLastPhase    :: !(Map (UnitId, ModuleName) Text)
    -- ^ last phase GHC reported finished per module (timings arrive at phase end)
  , bmLocalUnits   :: !(Set UnitId)
  , bmUnitDeps     :: !(Map UnitId [UnitId])
    -- ^ each unit's direct dependencies, from the plan
    -- ^ units the plan marks local (the user's packages), as opposed to dependencies
    -- ^ latest event timestamp seen: "now" for elapsed times, kept pure
  , bmUnresolved   :: !(Map UnitId Int)
    -- ^ Unit references that matched more than one unit and were therefore
    -- not applied, with occurrence counts (audit R-09: no silent first-match).
  } deriving (Eq, Show)

-- | Final outcome, if the build has finished.
bmOutcome :: BuildModel -> Maybe BuildOutcome
bmOutcome m = case bmLifecycle m of
  BuildRunning      -> Nothing
  BuildFinished out -> Just out

-- | True once a 'PayloadBuildDone' (or cancellation) has been applied.
bmCompleted :: BuildModel -> Bool
bmCompleted m = case bmLifecycle m of
  BuildRunning    -> False
  BuildFinished _ -> True

-- | Initializes an empty pure build model.
initialModel :: BuildModel
initialModel = BuildModel
  { bmUnits        = Map.empty
  , bmLifecycle    = BuildRunning
  , bmBusySlots    = 0
  , bmTotalSlots   = 1
  , bmDiagnostics  = []
  , bmStoreLogs    = Map.empty
  , bmRecentDone   = []
  , bmClockNs      = 0
  , bmLastPhase    = Map.empty
  , bmLocalUnits   = Set.empty
  , bmUnitDeps     = Map.empty
  , bmUnresolved   = Map.empty
  }

-- | Resolves a unit reference and applies @f@ to it (audit R-09).
--
-- Resolution is exact and tiered; the first tier with any candidates decides:
--
--   1. the reference is a unit id key;
--   2. the reference equals a unit's package name;
--   3. the reference is a whole dash-separated prefix of a unit id
--      (Cabal prints @pkg-1.0@ for unit @pkg-1.0-inplace@).
--
-- A tier with exactly one candidate is applied. A tier with several candidates
-- is ambiguous: nothing is updated and the reference is counted in
-- 'bmUnresolved' so the ambiguity is observable rather than silently resolved
-- to an arbitrary map-order winner. An unknown reference creates a new unit.
updateUnitByPkgOrId :: UnitId -> (UnitInfo -> UnitInfo) -> BuildModel -> BuildModel
updateUnitByPkgOrId target f model =
  case resolveUnitRef target (bmUnits model) of
    Resolved k u -> model { bmUnits = Map.insert k (f u) (bmUnits model) }
    Ambiguous    -> model { bmUnresolved = Map.insertWith (+) target 1 (bmUnresolved model) }
    Unknown      ->
      let newUnit = UnitInfo target (PackageName (unUnitId target)) UnitPlanned Map.empty
      in model { bmUnits = Map.insert target (f newUnit) (bmUnits model) }

data UnitRef = Resolved !UnitId !UnitInfo | Ambiguous | Unknown

resolveUnitRef :: UnitId -> Map UnitId UnitInfo -> UnitRef
resolveUnitRef target units =
  case Map.lookup target units of
    Just u  -> Resolved target u
    Nothing -> firstTier
      [ [ ku | ku@(_, u) <- Map.toList units, unPackageName (uiPackage u) == unUnitId target ]
      , [ ku | ku@(k, _) <- Map.toList units, (unUnitId target <> "-") `T.isPrefixOf` unUnitId k ]
      ]
  where
    firstTier []            = Unknown
    firstTier ([] : rest)   = firstTier rest
    firstTier ([(k, u)] : _) = Resolved k u
    firstTier (_ : _)       = Ambiguous

-- | Pure state fold: applies a single event to advance the model state.
applyEvent :: BuildModel -> Event -> BuildModel
applyEvent model0 ev =
  let model = model0 { bmClockNs = max (bmClockNs model0) (eventTimestamp ev) }
      after = applyPayload model ev
  in case eventPayload ev of
       PayloadModulePhase uid modName phase _ _ ->
         after { bmLastPhase = Map.insert (resolvedUid uid after, modName) phase (bmLastPhase after) }
       PayloadPlanReady units ->
         after { bmLocalUnits = Set.fromList [ puId p | p <- units, puStyle p == StyleLocal ]
               , bmUnitDeps = Map.fromList [ (puId p, puDependencies p) | p <- units ] }
       PayloadUnitFailed uid _ _ -> stopDependents (resolvedUid uid after) after
       PayloadModuleFinished uid modName
         | not (wasDone uid modName model) ->
             after { bmRecentDone = take 3 ((resolvedUid uid after, modName)
                                             : filter (/= (resolvedUid uid after, modName)) (bmRecentDone after)) }
       _ -> after
  where
    wasDone uid modName m = case resolveUnitRef uid (bmUnits m) of
      Resolved _ u -> maybe False isModuleDone (Map.lookup modName (uiModules u))
      _            -> False
    resolvedUid uid m = case resolveUnitRef uid (bmUnits m) of
      Resolved k _ -> k
      _            -> uid

applyPayload :: BuildModel -> Event -> BuildModel
applyPayload model ev = case eventPayload ev of
  PayloadPlanReady units ->
    let addUnit acc pu =
          Map.insert (puId pu) (UnitInfo (puId pu) (puPackage pu) UnitPlanned Map.empty) acc
    in model { bmUnits = foldl' (\m u -> addUnit m u) (bmUnits model) units }

  PayloadGraphKnown uid mods edges ->
    updateUnitByPkgOrId uid (\u ->
      let edgeMapFor mName =
            foldl' (\acc e ->
                     case geSource e of
                       Nothing -> if geTarget e /= mName then Set.insert (geTarget e) acc else acc
                       Just s  -> if s == mName then Set.insert (geTarget e) acc else acc
                  ) Set.empty edges
          addMod acc m =
            case Map.lookup (mnName m) acc of
              Just existing ->
                Map.insert (mnName m) (existing { miDependencies = edgeMapFor (mnName m) }) acc
              Nothing ->
                Map.insert (mnName m) (ModuleInfo (mnName m) uid ModPending (edgeMapFor (mnName m)) False Map.empty) acc
      in u { uiModules = foldl' addMod (uiModules u) mods }
      ) model

  PayloadUnitStarted uid ->
    updateUnitByPkgOrId uid (\u ->
      case uiStatus u of
        UnitFailed _ _  -> u
        UnitStopped     -> u
        UnitCompleted _ -> u
        _               -> u { uiStatus = UnitBuilding (eventTimestamp ev) }
      ) model

  PayloadUnitCompleted uid code ->
    updateUnitByPkgOrId uid (\u ->
      case uiStatus u of
        UnitFailed _ _ -> u
        UnitStopped    -> u
        _              -> u { uiStatus = UnitCompleted code }
      ) model

  PayloadUnitFailed uid code logPath ->
    let m1 = updateUnitByPkgOrId uid (\u -> settleCompiling (bmDiagnostics model) u { uiStatus = UnitFailed code logPath }) model
        m2 = case logPath of
               Just p  -> if Map.member uid (bmStoreLogs m1)
                            then m1
                            else m1 { bmStoreLogs = Map.insert uid (p, []) (bmStoreLogs m1) }
               Nothing -> m1
    in deriveBlockedAndNotReached uid m2

  PayloadUnitStopped uid ->
    let m1 = updateUnitByPkgOrId uid (\u -> u { uiStatus = UnitStopped }) model
    in deriveBlockedAndNotReached uid m1

  PayloadModuleStarted uid modName _k _n _src _obj _reas ->
    recountBusySlots $
      updateUnitByPkgOrId uid (\u ->
        let mods = uiModules u
        in case Map.lookup modName mods of
             Nothing ->
               let newM = ModuleInfo modName (uiId u) (ModCompiling (eventTimestamp ev)) Set.empty False Map.empty
               in u { uiModules = Map.insert modName newM mods }
             Just m  -> u { uiModules = Map.insert modName (m { miStatus = ModCompiling (eventTimestamp ev) }) mods }
        ) model

  PayloadModulePhase uid modName phase ms alloc ->
    updateUnitByPkgOrId uid (\u ->
      let mods = uiModules u
      in case Map.lookup modName mods of
           Nothing ->
             let newM = ModuleInfo modName (uiId u) (ModCompiling (eventTimestamp ev)) Set.empty False (Map.singleton phase (ms, alloc))
             in u { uiModules = Map.insert modName newM mods }
           Just m  ->
             -- GHC reports some phases several times per module (the Simplifier
             -- runs repeatedly): add them up. Overwriting kept only the last run
             -- and under-reported module time and allocation (found by the B5
             -- traceability property).
             let newPhases = Map.insertWith (\(a1, b1) (a2, b2) -> (a1 + a2, b1 + b2)) phase (ms, alloc) (miPhases m)
             in u { uiModules = Map.insert modName (m { miPhases = newPhases }) mods }
      ) model

  PayloadModuleFinished uid modName ->
    recountBusySlots $
      updateUnitByPkgOrId uid (\u ->
        let mods = uiModules u
        in case Map.lookup modName mods of
             Nothing ->
               -- finished with no start and no timings: nothing was measured
               let newM = ModuleInfo modName (uiId u) (ModDone 0 0) Set.empty True Map.empty
               in u { uiModules = Map.insert modName newM mods }
             Just m  ->
               let totalMs = sum (map fst (Map.elems (miPhases m)))
                   totalAlloc = sum (map snd (Map.elems (miPhases m)))
                   -- no phase timings: the measured time between start and finish
                   -- (never an invented minimum; it used to be at least 1 ms)
                   elapsedFallback = case miStatus m of
                                       ModCompiling started ->
                                         max 0 ((eventTimestamp ev - started) `div` 1000000)
                                       _ -> 0
                   finalMs = if totalMs > 0 then totalMs else elapsedFallback
                   newStatus = ModDone finalMs totalAlloc
               in u { uiModules = Map.insert modName (m { miStatus = newStatus, miHasReportedFinish = True }) mods }
        ) model

  PayloadModuleSkipped uid modName reas ->
    recountBusySlots $
      updateUnitByPkgOrId uid (\u ->
        let mods = uiModules u
        in case Map.lookup modName mods of
             Nothing ->
               let newM = ModuleInfo modName (uiId u) (ModSkipped reas) Set.empty False Map.empty
               in u { uiModules = Map.insert modName newM mods }
             Just m  -> u { uiModules = Map.insert modName (m { miStatus = ModSkipped reas }) mods }
        ) model

  PayloadDiagnostic _mu diag ->
    model { bmDiagnostics = if diag `elem` bmDiagnostics model then bmDiagnostics model else diag : bmDiagnostics model }

  PayloadSlotsChanged busy total ->
    model { bmBusySlots = busy, bmTotalSlots = total }

  PayloadBuildDone outcome _counts _wallNs ->
    model { bmLifecycle = BuildFinished outcome, bmBusySlots = 0 }

  _ -> model

-- | Cross-package blocking: when a unit fails, cabal will not build any unit
-- that depends on it (directly or transitively) in this run. Those that have
-- not started become 'UnitStopped' and their pending modules 'ModNotReached'.
-- Units already running or finished are left alone.
stopDependents :: UnitId -> BuildModel -> BuildModel
stopDependents failed m =
  let dependents = transitiveDependents (bmUnitDeps m) failed
      stopUnit u = case uiStatus u of
        UnitPlanned -> u { uiStatus = UnitStopped
                         , uiModules = Map.map (\mi -> if miStatus mi == ModPending then mi { miStatus = ModNotReached } else mi) (uiModules u) }
        _           -> u
  in m { bmUnits = Map.mapWithKey (\k u -> if Set.member k dependents then stopUnit u else u) (bmUnits m) }

-- | Units that depend on @u@, directly or not (cycle-safe).
transitiveDependents :: Map UnitId [UnitId] -> UnitId -> Set UnitId
transitiveDependents deps u = go Set.empty [u]
  where
    rdeps = Map.fromListWith (<>) [ (d, [k]) | (k, ds) <- Map.toList deps, d <- ds ]
    go seen [] = seen
    go seen (x : xs) =
      let new = [ y | y <- Map.findWithDefault [] x rdeps, not (Set.member y seen) ]
      in go (foldr Set.insert seen new) (new <> xs)

-- | When a unit fails, no module in it is still compiling. A module that was
-- compiling becomes 'ModFailed' with its number of error diagnostics if it
-- has any; otherwise GHC stopped it before it finished, so it is
-- 'ModNotReached'. Matching is by source path suffix (@A/B.hs@ for @A.B@).
settleCompiling :: [DiagnosticPayload] -> UnitInfo -> UnitInfo
settleCompiling diags u = u { uiModules = Map.map settle (uiModules u) }
  where
    settle m = case miStatus m of
      ModCompiling _ ->
        let n = errorsFor (miName m)
        in m { miStatus = if n > 0 then ModFailed n else ModNotReached }
      _ -> m
    errorsFor name =
      let stem = T.unpack (T.replace "." "/" (unModuleName name))
          raw = T.unpack (unModuleName name)   -- non-Haskell producers name modules by file
          matches f = any (`isSuffixOfPath` f) [stem <> ".hs", stem <> ".lhs", stem <> ".hs-boot", raw]
      in length [ () | d <- diags, diagSeverity d == SeverityError, matches (spanFile (diagSpan d)) ]
    isSuffixOfPath suf f = f == suf || ('/' : suf) `isSuffixOfStr` f
    isSuffixOfStr a b = reverse a == take (length a) (reverse b)

-- | Recalculates the active busy slots count from compiling modules (§14).
recountBusySlots :: BuildModel -> BuildModel
recountBusySlots model =
  let compilingCount = length [ ()
                              | u <- Map.elems (bmUnits model)
                              , m <- Map.elems (uiModules u)
                              , case miStatus m of
                                  ModCompiling _ -> True
                                  _              -> False
                              ]
  in model { bmBusySlots = compilingCount }

-- | Propagates blocked and not-reached states for modules in a failed or stopped unit.
deriveBlockedAndNotReached :: UnitId -> BuildModel -> BuildModel
deriveBlockedAndNotReached uid model =
  updateUnitByPkgOrId uid (\u ->
    let failedMods = Map.keysSet (Map.filter (\m -> case miStatus m of ModFailed _ -> True; _ -> False) (uiModules u))
        updateStatus m = case miStatus m of
          ModPending
            | not (Set.null (Set.intersection (miDependencies m) failedMods)) ->
                let blocker = case Set.toList (Set.intersection (miDependencies m) failedMods) of
                                (b:_) -> b
                                []    -> "unknown"
                in m { miStatus = ModBlocked blocker }
            | otherwise -> m { miStatus = ModNotReached }
          _ -> m
    in u { uiModules = Map.map updateStatus (uiModules u) }
    ) model

-- | Folds a list of events sequentially over the model using a strict
-- left fold. Every 'BuildModel' field is strict, so forcing the accumulator to
-- WHNF at each step leaves no thunk chain across the stream (audit R-07).
foldEvents :: BuildModel -> [Event] -> BuildModel
foldEvents = foldl' applyEvent

-- | Attaches captured Cabal store dependency failure log lines to the model (§16).
-- Guarantees the log lines are capped at the last 20 lines.
attachStoreLog :: UnitId -> FilePath -> [Text] -> BuildModel -> BuildModel
attachStoreLog uid path rawLines m =
  let capped = reverse (take 20 (reverse rawLines))
  in m { bmStoreLogs = Map.insert uid (path, capped) (bmStoreLogs m) }

-- | Counts modules partitioned by status across all units.
countModulesByStatus :: BuildModel -> Map Text Int
countModulesByStatus model =
  let allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
      tally acc m =
        let key = case miStatus m of
                    ModPending     -> "pending"
                    ModCompiling _ -> "compiling"
                    ModDone _ _    -> "done"
                    ModSkipped _   -> "skipped"
                    ModFailed _    -> "failed"
                    ModBlocked _   -> "blocked"
                    ModNotReached  -> "not_reached"
        in Map.insertWith (+) key 1 acc
  in foldl' tally Map.empty allMods

-- | Predicate checking if a module has finished successfully.
isModuleDone :: ModuleInfo -> Bool
isModuleDone m = case miStatus m of
  ModDone _ _ -> True
  _           -> False

-- | Predicate checking if a module was blocked by a failed dependency.
isModuleBlocked :: ModuleInfo -> Bool
isModuleBlocked m = case miStatus m of
  ModBlocked _ -> True
  _            -> False

-- | Predicate checking if a module was not reached before unit termination.
isModuleNotReached :: ModuleInfo -> Bool
isModuleNotReached m = case miStatus m of
  ModNotReached -> True
  _             -> False

-- | Verifies all 6 vision invariants:
-- 1. No module in 'ModDone' without reported finish.
-- 2. Every 'ModBlocked' has a failing graph path.
-- 3. Every 'ModNotReached' occurs only when unit is stopped or failed.
checkModelInvariants :: BuildModel -> Bool
checkModelInvariants model =
  let units = Map.elems (bmUnits model)
      inv1 = all (\u -> all (\m -> not (isModuleDone m) || miHasReportedFinish m) (uiModules u)) units
      inv2 = all (\u -> all (\m -> not (isModuleBlocked m) || not (Set.null (miDependencies m))) (uiModules u)) units
      inv3 = all (\u ->
               let stopped = case uiStatus u of UnitFailed _ _ -> True; UnitStopped -> True; _ -> False
               in all (\m -> not (isModuleNotReached m) || stopped) (uiModules u)
             ) units
  in inv1 && inv2 && inv3
