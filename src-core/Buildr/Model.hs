-- |
-- Module      : Buildr.Model
-- Description : Pure domain model and state machine for Haskell build tracking.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure state model folded over the Event stream. Enforces the core invariants
-- across unit and module transitions. All functions are pure, total, and stack-safe.
module Buildr.Model
  ( -- * Module & Unit States
    ModuleStatus (..)
  , UnitStatus (..)
  , PhaseCoverage (..)
  , DurationKind (..)
  , ModuleTiming (..)
  , ModuleInfo (..)
  , mkModuleInfo
  , UnitInfo (..)
  , mkUnitInfo
  , BuildStartedMeta (..)
  , DiagnosticRecord (..)
  , BuildFinality (..)
  , BuildModel (..)
  , BuildLifecycle (..)
  , bmOutcome
  , bmCompleted
  , bmFinality

    -- * Model Lifecycle
  , initialModel
  , applyEvent
  , foldEvents
  , attachStoreLog

    -- * Queries & Invariant Checks
  , InvariantViolation (..)
  , countModulesByStatus
  , isModuleDone
  , isModuleBlocked
  , isModuleNotReached
  , checkModelInvariants
  , checkModelInvariantsDetailed
  , transitiveDependents
  ) where

import Buildr.Event
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Detailed state for an individual module in the build graph.
data ModuleStatus
  = ModPending
  | -- | Started timestamp in monotonic ns (0 when start unknown; see 'miStartNs')
    ModCompiling !Int64
  | -- | Duration in ms, allocation in bytes
    ModDone !Int64 !Int64
  | -- | Reason reported by GHC
    ModSkipped !Text
  | -- | Error count
    ModFailed !Int
  | -- | Blocker module name
    ModBlocked !ModuleName
  | -- | Compiling when unit failed or build was cancelled (IMP-D07)
    ModInterrupted
  | ModNotReached
  deriving stock (Eq, Show)

-- | Detailed state for a Cabal package unit.
data UnitStatus
  = UnitPlanned
  | UnitBuilding !Int64
  | UnitCompleted !Int
  | UnitFailed !Int !(Maybe FilePath)
  | UnitStopped
  deriving stock (Eq, Show)

-- | Coverage level of reported GHC phase timings for a module.
data PhaseCoverage
  = NoPhaseTiming
  | SomePhaseTiming
  | CompletePhaseTiming
  deriving stock (Eq, Show)

-- | Provenance of a module's reported/derived duration.
data DurationKind
  = DurationPhaseSum
  | DurationElapsed
  | DurationUnknown
  deriving stock (Eq, Show)

-- | Structured timing provenance for a module (Dashboard Rev 1.2).
data ModuleTiming = ModuleTiming
  { mtDurationMs :: !(Maybe Int64)
  , mtDurationKind :: !DurationKind
  , mtAllocationBytes :: !(Maybe Int64)
  , mtPhaseCoverage :: !PhaseCoverage
  }
  deriving stock (Eq, Show)

-- | State tracking record for an individual module.
data ModuleInfo = ModuleInfo
  { miName :: !ModuleName
  , miUnit :: !UnitId
  , miStatus :: !ModuleStatus
  , miDependencies :: !(Set ModuleName)
  -- ^ Non-SOURCE local dependencies
  , miSourceDeps :: !(Set ModuleName)
  -- ^ {-# SOURCE #-} metadata only (excluded from blocking/DAG)
  , miSourcePath :: !FilePath
  , miStartNs :: !(Maybe Int64)
  -- ^ First observed ModuleStarted timestamp
  , miTiming :: !(Maybe ModuleTiming)
  , miHasReportedFinish :: !Bool
  , miPhases :: !(Map Text (Int64, Int64))
  , miPhasesUs :: !(Map Text Int64)
  }
  deriving stock (Eq, Show)

-- | Smart constructor initializing optional Dashboard v1.2 metadata fields.
mkModuleInfo :: ModuleName -> UnitId -> ModuleStatus -> Set ModuleName -> Bool -> Map Text (Int64, Int64) -> ModuleInfo
mkModuleInfo name uid st deps fin phases =
  ModuleInfo name uid st deps Set.empty "" Nothing Nothing fin phases Map.empty

-- | State tracking record for a Cabal unit.
data UnitInfo = UnitInfo
  { uiId :: !UnitId
  , uiPackage :: !PackageName
  , uiStatus :: !UnitStatus
  , uiStartedNs :: !(Maybe Int64)
  , uiFinishedNs :: !(Maybe Int64)
  , uiModules :: !(Map ModuleName ModuleInfo)
  }
  deriving stock (Eq, Show)

-- | Smart constructor initializing optional unit timestamps.
mkUnitInfo :: UnitId -> PackageName -> UnitStatus -> Map ModuleName ModuleInfo -> UnitInfo
mkUnitInfo uid pkg st = UnitInfo uid pkg st Nothing Nothing

-- | Metadata captured from the opening @BuildStarted@ event.
data BuildStartedMeta = BuildStartedMeta
  { bsmBuildrVersion :: !Text
  , bsmCabalVersion :: !Text
  , bsmGhcVersion :: !Text
  , bsmProfile :: !Text
  , bsmUserFlags :: ![Text]
  }
  deriving stock (Eq, Show)

-- | Diagnostic record preserving optional unit identity and monotonic arrival index.
data DiagnosticRecord = DiagnosticRecord
  { drUnit :: !(Maybe UnitId)
  , drPayload :: !DiagnosticPayload
  , drArrivalIndex :: !Int64
  }
  deriving stock (Eq, Show)

-- | Rich build finality classification (Dashboard Rev 1.2).
data BuildFinality
  = FinalRunning
  | FinalSuccess
  | FinalFailure
  | FinalCancelled
  | FinalInterrupted
  | FinalBuildrError
  deriving stock (Eq, Show)

-- | Build lifecycle. A single sum type replaces the former independent
-- @Bool@ + @Maybe BuildOutcome@ pair, so "completed without outcome" and
-- "running with outcome" are unrepresentable.
data BuildLifecycle
  = BuildRunning
  | BuildFinished !BuildOutcome
  deriving stock (Eq, Show)

-- | Structured violation returned by 'checkModelInvariantsDetailed'.
data InvariantViolation = InvariantViolation
  { ivName :: !Text
  , ivDetail :: !Text
  }
  deriving stock (Eq, Show)

-- | The canonical pure build state model.
data BuildModel = BuildModel
  { bmUnits :: !(Map UnitId UnitInfo)
  , bmLifecycle :: !BuildLifecycle
  , bmBusySlots :: !Int
  , bmTotalSlots :: !Int
  , bmDiagnostics :: ![DiagnosticPayload]
  , bmDiagnosticRecords :: ![DiagnosticRecord]
  , bmDiagnosticKeys :: !(Set (Maybe UnitId, FilePath, Int, Int, Int, Int, Maybe Int, [Text]))
  , bmNextDiagIndex :: !Int64
  , bmStoreLogs :: !(Map UnitId (FilePath, [Text]))
  , bmRecentDone :: ![(UnitId, ModuleName)]
  -- ^ the last three modules to finish, newest first (for the live view)
  , bmClockNs :: !Int64
  , bmLastPhase :: !(Map (UnitId, ModuleName) Text)
  -- ^ last phase GHC reported finished per module (timings arrive at phase end)
  , bmLocalUnits :: !(Set UnitId)
  , bmUnitDeps :: !(Map UnitId [UnitId])
  -- ^ each unit's direct dependencies, from the plan
  , bmUnresolved :: !(Map UnitId Int)
  -- ^ Unit references that matched more than one unit and were therefore
  -- not applied, with occurrence counts (no silent first-match).
  , bmStartedMeta :: !(Maybe BuildStartedMeta)
  , bmGraphCoverage :: !(Map UnitId GraphCoverage)
  , bmLinking :: !(Map UnitId Text)
  , bmCabalLogs :: ![Text]
  , bmAnomalies :: ![Text]
  }
  deriving stock (Eq, Show)

-- | Final outcome, if the build has finished.
bmOutcome :: BuildModel -> Maybe BuildOutcome
bmOutcome m = case bmLifecycle m of
  BuildRunning -> Nothing
  BuildFinished out -> Just out

-- | True once a 'PayloadBuildDone' (or cancellation) has been applied.
bmCompleted :: BuildModel -> Bool
bmCompleted m = case bmLifecycle m of
  BuildRunning -> False
  BuildFinished _ -> True

-- | Maps lifecycle to Dashboard Rev 1.2 'BuildFinality'.
bmFinality :: BuildModel -> BuildFinality
bmFinality m = case bmLifecycle m of
  BuildRunning -> FinalRunning
  BuildFinished BuildSuccess -> FinalSuccess
  BuildFinished BuildFailed -> FinalFailure
  BuildFinished BuildCancelled -> FinalCancelled

-- | Initializes an empty pure build model.
initialModel :: BuildModel
initialModel =
  BuildModel
    { bmUnits = Map.empty
    , bmLifecycle = BuildRunning
    , bmBusySlots = 0
    , bmTotalSlots = 1
    , bmDiagnostics = []
    , bmDiagnosticRecords = []
    , bmDiagnosticKeys = Set.empty
    , bmNextDiagIndex = 1
    , bmStoreLogs = Map.empty
    , bmRecentDone = []
    , bmClockNs = 0
    , bmLastPhase = Map.empty
    , bmLocalUnits = Set.empty
    , bmUnitDeps = Map.empty
    , bmUnresolved = Map.empty
    , bmStartedMeta = Nothing
    , bmGraphCoverage = Map.empty
    , bmLinking = Map.empty
    , bmCabalLogs = []
    , bmAnomalies = []
    }

recordAnomaly :: Text -> BuildModel -> BuildModel
recordAnomaly msg m = m{bmAnomalies = msg : bmAnomalies m}

-- | Resolves a unit reference and applies @f@ to it.
updateUnitByPkgOrId :: UnitId -> (UnitInfo -> UnitInfo) -> BuildModel -> BuildModel
updateUnitByPkgOrId target f model =
  case resolveUnitRef target (bmUnits model) of
    Resolved k u -> model{bmUnits = Map.insert k (f u) (bmUnits model)}
    Ambiguous -> model{bmUnresolved = Map.insertWith (+) target 1 (bmUnresolved model)}
    Unknown ->
      let newUnit = mkUnitInfo target (PackageName (unUnitId target)) UnitPlanned Map.empty
       in model{bmUnits = Map.insert target (f newUnit) (bmUnits model)}

data UnitRef = Resolved !UnitId !UnitInfo | Ambiguous | Unknown

resolveUnitRef :: UnitId -> Map UnitId UnitInfo -> UnitRef
resolveUnitRef target units =
  case Map.lookup target units of
    Just u -> Resolved target u
    Nothing ->
      firstTier
        [ [ku | ku@(_, u) <- Map.toList units, unPackageName (uiPackage u) == unUnitId target]
        , [ku | ku@(k, _) <- Map.toList units, (unUnitId target <> "-") `T.isPrefixOf` unUnitId k]
        ]
 where
  firstTier [] = Unknown
  firstTier ([] : rest) = firstTier rest
  firstTier ([(k, u)] : _) = Resolved k u
  firstTier (_ : _) = Ambiguous

resolvedUid :: UnitId -> BuildModel -> UnitId
resolvedUid uid m = case resolveUnitRef uid (bmUnits m) of
  Resolved k _ -> k
  _ -> uid

-- | Pure state fold: applies a single event to advance the model state.
applyEvent :: BuildModel -> Event -> BuildModel
applyEvent model0 ev =
  let model = model0{bmClockNs = max (bmClockNs model0) (eventTimestamp ev)}
      after = applyPayload model ev
   in case eventPayload ev of
        PayloadModulePhase uid modName phase _ _ _ ->
          after{bmLastPhase = Map.insert (resolvedUid uid after, modName) phase (bmLastPhase after)}
        PayloadPlanReady units ->
          after
            { bmLocalUnits = Set.fromList [puId p | p <- units, puStyle p == StyleLocal]
            , bmUnitDeps = Map.fromList [(puId p, puDependencies p) | p <- units]
            }
        PayloadUnitFailed uid _ _
          | not (wasTerminal uid model) -> stopDependents (resolvedUid uid after) after
        PayloadUnitCompleted uid code
          | code /= 0 && not (wasTerminal uid model) -> stopDependents (resolvedUid uid after) after
        PayloadModuleFinished uid modName
          | not (wasDone uid modName model) ->
              after
                { bmRecentDone =
                    take
                      3
                      ( (resolvedUid uid after, modName)
                          : filter (/= (resolvedUid uid after, modName)) (bmRecentDone after)
                      )
                }
        _ -> after
 where
  wasDone uid modName m = case resolveUnitRef uid (bmUnits m) of
    Resolved _ u -> maybe False isModuleDone (Map.lookup modName (uiModules u))
    _ -> False
  wasTerminal uid m = case resolveUnitRef uid (bmUnits m) of
    Resolved _ u -> isTerminalUnit (uiStatus u)
    _ -> False

isTerminalUnit :: UnitStatus -> Bool
isTerminalUnit = \case
  UnitCompleted _ -> True
  UnitFailed _ _ -> True
  UnitStopped -> True
  _ -> False

isTerminalMod :: ModuleStatus -> Bool
isTerminalMod = \case
  ModDone _ _ -> True
  ModFailed _ -> True
  ModSkipped _ -> True
  _ -> False

applyPayload :: BuildModel -> Event -> BuildModel
applyPayload model ev = case eventPayload ev of
  PayloadBuildStarted bVer cVer gVer prof flags ->
    model{bmStartedMeta = Just (BuildStartedMeta bVer cVer gVer prof flags)}
  PayloadPlanReady units ->
    -- Preserve existing live unit/module state on duplicate PlanReady (R-H14).
    let addUnit acc pu =
          Map.insertWith (\_ old -> old) (puId pu) (mkUnitInfo (puId pu) (puPackage pu) UnitPlanned Map.empty) acc
     in model{bmUnits = foldl' addUnit (bmUnits model) units}
  PayloadGraphKnown uid mods edges ->
    let selfEdges = [() | e <- edges, geSource e == Just (geTarget e)]
        srcLessEdges = [() | e <- edges, case geSource e of Nothing -> True; Just _ -> False]
        m0 =
          if null selfEdges
            then model
            else recordAnomaly ("GraphKnown for " <> unUnitId uid <> ": ignored " <> T.pack (show (length selfEdges)) <> " self-edge(s)") model
        m0b =
          if null srcLessEdges
            then m0
            else recordAnomaly ("GraphKnown for " <> unUnitId uid <> ": ignored " <> T.pack (show (length srcLessEdges)) <> " edge(s) without source") m0
        -- source-scan graphs are always partial by Protocol v1 / Dashboard Rev 1.2
        m1 = m0b{bmGraphCoverage = Map.insert (resolvedUid uid m0b) GraphPartial (bmGraphCoverage m0b)}
     in updateUnitByPkgOrId
          uid
          ( \u ->
              let edgesFor isSrc mName =
                    foldl'
                      ( \acc e ->
                          if geIsSourceImport e /= isSrc
                            then acc
                            else case geSource e of
                              Nothing -> acc
                              Just s -> if s == mName && geTarget e /= mName then Set.insert (geTarget e) acc else acc
                      )
                      Set.empty
                      edges
                  addMod acc mn =
                    let regular = edgesFor False (mnName mn)
                        srcOnly = edgesFor True (mnName mn)
                     in case Map.lookup (mnName mn) acc of
                          Just existing ->
                            Map.insert
                              (mnName mn)
                              ( existing
                                  { miDependencies = regular
                                  , miSourceDeps = srcOnly
                                  , miSourcePath = if null (miSourcePath existing) then mnSourcePath mn else miSourcePath existing
                                  }
                              )
                              acc
                          Nothing ->
                            let base = mkModuleInfo (mnName mn) (uiId u) ModPending regular False Map.empty
                             in Map.insert
                                  (mnName mn)
                                  (base{miSourceDeps = srcOnly, miSourcePath = mnSourcePath mn})
                                  acc
               in u{uiModules = foldl' addMod (uiModules u) mods}
          )
          m1
  PayloadUnitStarted uid ->
    updateUnitByPkgOrId
      uid
      ( \u ->
          if isTerminalUnit (uiStatus u)
            then u
            else
              u
                { uiStatus = UnitBuilding (eventTimestamp ev)
                , uiStartedNs = case uiStartedNs u of Just t -> Just t; Nothing -> Just (eventTimestamp ev)
                }
      )
      model
  PayloadUnitCompleted uid code ->
    if code /= 0
      then
        -- Non-zero exitCode on UnitCompleted is treated as Failed + protocol anomaly
        let mAnom = recordAnomaly ("UnitCompleted with non-zero exitCode " <> T.pack (show code) <> " for " <> unUnitId uid) model
         in applyUnitFailure uid code Nothing mAnom
      else case resolveUnitRef uid (bmUnits model) of
        Resolved _ u
          | isTerminalUnit (uiStatus u) && uiStatus u /= UnitCompleted code ->
              recordAnomaly ("Conflicting terminal event UnitCompleted for " <> unUnitId uid) model
        _ ->
          recountBusySlots $
            updateUnitByPkgOrId
              uid
              ( \u ->
                  if isTerminalUnit (uiStatus u)
                    then u
                    else
                      let settleMod m = case miStatus m of
                            ModCompiling _ -> m{miStatus = ModSkipped "unit completed without reported finish"}
                            _ -> m
                       in u
                            { uiStatus = UnitCompleted code
                            , uiFinishedNs = case uiFinishedNs u of Just t -> Just t; Nothing -> Just (eventTimestamp ev)
                            , uiModules = Map.map settleMod (uiModules u)
                            }
              )
              model
  PayloadUnitFailed uid code logPath ->
    applyUnitFailure uid code logPath model
  PayloadUnitStopped uid ->
    case resolveUnitRef uid (bmUnits model) of
      Resolved _ u
        | isTerminalUnit (uiStatus u) && uiStatus u /= UnitStopped ->
            recordAnomaly ("Conflicting terminal event UnitStopped for " <> unUnitId uid) model
      _ ->
        let m1 =
              updateUnitByPkgOrId
                uid
                ( \u ->
                    if isTerminalUnit (uiStatus u)
                      then u
                      else
                        let settleMod m = case miStatus m of
                              ModCompiling _ -> m{miStatus = ModNotReached}
                              _ -> m
                         in u
                              { uiStatus = UnitStopped
                              , uiFinishedNs = case uiFinishedNs u of Just t -> Just t; Nothing -> Just (eventTimestamp ev)
                              , uiModules = Map.map settleMod (uiModules u)
                              }
                )
                model
            m2 = deriveBlockedAndNotReached uid m1
         in recountBusySlots m2
  PayloadModuleStarted uid modName _k _n src _obj _reas
    | bmCompleted model ->
        recordAnomaly ("ModuleStarted after BuildDone for " <> unUnitId uid <> "/" <> unModuleName modName) model
    | otherwise ->
        let checkTerm = case resolveUnitRef uid (bmUnits model) of
              Resolved _ u
                | isTerminalUnit (uiStatus u) ->
                    Just ("ModuleStarted after terminal unit state for " <> unUnitId uid <> "/" <> unModuleName modName)
                | Just mi <- Map.lookup modName (uiModules u)
                , isTerminalMod (miStatus mi) ->
                    Just ("ModuleStarted after terminal state for " <> unUnitId uid <> "/" <> unModuleName modName)
              _ -> Nothing
            m0 = maybe model (`recordAnomaly` model) checkTerm
         in recountBusySlots $
              updateUnitByPkgOrId
                uid
                ( \u ->
                    if isTerminalUnit (uiStatus u)
                      then u
                      else
                        let mods = uiModules u
                         in case Map.lookup modName mods of
                              Nothing ->
                                let base = mkModuleInfo modName (uiId u) (ModCompiling (eventTimestamp ev)) Set.empty False Map.empty
                                 in u{uiModules = Map.insert modName (base{miSourcePath = src, miStartNs = Just (eventTimestamp ev)}) mods}
                              Just m
                                | isTerminalMod (miStatus m) -> u
                                | ModCompiling _ <- miStatus m ->
                                    -- Repeated start preserves original start timestamp
                                    u{uiModules = Map.insert modName (m{miSourcePath = if null (miSourcePath m) then src else miSourcePath m}) mods}
                                | otherwise ->
                                    u
                                      { uiModules =
                                          Map.insert
                                            modName
                                            ( m
                                                { miStatus = ModCompiling (eventTimestamp ev)
                                                , miSourcePath = if null (miSourcePath m) then src else miSourcePath m
                                                , miStartNs = Just (eventTimestamp ev)
                                                }
                                            )
                                            mods
                                      }
                )
                m0
  PayloadModulePhase uid modName phase ms alloc mUs ->
    let missingStart = case resolveUnitRef uid (bmUnits model) of
          Resolved _ u -> case Map.lookup modName (uiModules u) of
            Just _ -> False
            Nothing -> True
          _ -> True
        m0 =
          if missingStart
            then recordAnomaly ("ModulePhase without ModuleStarted for " <> unUnitId uid <> "/" <> unModuleName modName) model
            else model
        usDelta = case mUs of
          Just u | u >= 0 -> Map.singleton phase u
          _ -> Map.empty
     in updateUnitByPkgOrId
          uid
          ( \u ->
              let mods = uiModules u
               in case Map.lookup modName mods of
                    Nothing
                      | isTerminalUnit (uiStatus u) || bmCompleted model -> u
                      | otherwise ->
                          let phases = Map.singleton phase (ms, alloc)
                              timing = ModuleTiming (if ms > 0 then Just ms else Nothing) DurationPhaseSum (Just alloc) SomePhaseTiming
                              base = mkModuleInfo modName (uiId u) (ModCompiling 0) Set.empty False phases
                           in u{uiModules = Map.insert modName (base{miStartNs = Nothing, miTiming = Just timing, miPhasesUs = usDelta}) mods}
                    Just m ->
                      let newPhases = Map.insertWith (\(a1, b1) (a2, b2) -> (a1 + a2, b1 + b2)) phase (ms, alloc) (miPhases m)
                          newPhasesUs = case mUs of
                            Just us | us >= 0 -> Map.insertWith (+) phase us (miPhasesUs m)
                            _ -> miPhasesUs m
                          totalMs = sum (map fst (Map.elems newPhases))
                          totalAlloc = sum (map snd (Map.elems newPhases))
                          timing =
                            ModuleTiming
                              (if totalMs > 0 then Just totalMs else Nothing)
                              (if totalMs > 0 then DurationPhaseSum else DurationUnknown)
                              (Just totalAlloc)
                              SomePhaseTiming
                       in u{uiModules = Map.insert modName (m{miPhases = newPhases, miPhasesUs = newPhasesUs, miTiming = Just timing}) mods}
          )
          m0
  PayloadModuleFinished uid modName ->
    recountBusySlots $
      updateUnitByPkgOrId
        uid
        ( \u ->
            if isTerminalUnit (uiStatus u)
              then u
              else
                let mods = uiModules u
                 in case Map.lookup modName mods of
                      Nothing ->
                        -- Finished with no start and no timings: duration is unknown (never invented 0 ms)
                        let timing = ModuleTiming Nothing DurationUnknown Nothing NoPhaseTiming
                            base = mkModuleInfo modName (uiId u) (ModDone 0 0) Set.empty True Map.empty
                         in u{uiModules = Map.insert modName (base{miTiming = Just timing}) mods}
                      Just m -> case miStatus m of
                        ModFailed _ -> u
                        ModSkipped _ -> u
                        ModDone firstMs _ ->
                          -- Idempotent repeat finish (D1): preserve first observed duration,
                          -- refreshing only reported phase/allocation totals.
                          let hasPhases = not (Map.null (miPhases m))
                              totalMs = sum (map fst (Map.elems (miPhases m)))
                              totalAlloc = sum (map snd (Map.elems (miPhases m)))
                              mAlloc = if hasPhases then Just totalAlloc else Nothing
                              cov = if hasPhases then SomePhaseTiming else NoPhaseTiming
                              timing =
                                case miTiming m of
                                  Just prev ->
                                    prev
                                      { mtAllocationBytes = mAlloc
                                      , mtPhaseCoverage = cov
                                      , mtDurationMs = if totalMs > 0 then Just totalMs else mtDurationMs prev
                                      , mtDurationKind = if totalMs > 0 then DurationPhaseSum else mtDurationKind prev
                                      }
                                  Nothing -> ModuleTiming (if totalMs > 0 then Just totalMs else Just firstMs) (if totalMs > 0 then DurationPhaseSum else DurationElapsed) mAlloc cov
                           in u
                                { uiModules =
                                    Map.insert
                                      modName
                                      ( m
                                          { miStatus = ModDone firstMs (if hasPhases then totalAlloc else 0)
                                          , miTiming = Just timing
                                          }
                                      )
                                      mods
                                }
                        _ ->
                          let hasPhases = not (Map.null (miPhases m))
                              totalMs = sum (map fst (Map.elems (miPhases m)))
                              totalAlloc = sum (map snd (Map.elems (miPhases m)))
                              mElapsed = case miStartNs m of
                                Just s -> Just (max 0 ((eventTimestamp ev - s) `div` 1000000))
                                Nothing -> case miStatus m of
                                  ModCompiling s | s > 0 -> Just (max 0 ((eventTimestamp ev - s) `div` 1000000))
                                  _ -> Nothing
                              (mDur, durKind)
                                | totalMs > 0 = (Just totalMs, DurationPhaseSum)
                                | Just e <- mElapsed = (Just e, DurationElapsed)
                                | otherwise = (Nothing, DurationUnknown)
                              mAlloc = if hasPhases then Just totalAlloc else Nothing
                              cov = if hasPhases then SomePhaseTiming else NoPhaseTiming
                              timing = ModuleTiming mDur durKind mAlloc cov
                              finalMs = fromMaybe 0 mDur
                              finalAlloc = if hasPhases then totalAlloc else 0
                           in u
                                { uiModules =
                                    Map.insert
                                      modName
                                      ( m
                                          { miStatus = ModDone finalMs finalAlloc
                                          , miTiming = Just timing
                                          , miHasReportedFinish = True
                                          }
                                      )
                                      mods
                                }
        )
        model
  PayloadModuleSkipped uid modName reas ->
    recountBusySlots $
      updateUnitByPkgOrId
        uid
        ( \u ->
            if isTerminalUnit (uiStatus u)
              then u
              else
                let mods = uiModules u
                 in case Map.lookup modName mods of
                      Nothing ->
                        u{uiModules = Map.insert modName (mkModuleInfo modName (uiId u) (ModSkipped reas) Set.empty False Map.empty) mods}
                      Just m
                        | isTerminalMod (miStatus m) -> u
                        | otherwise ->
                            u{uiModules = Map.insert modName (m{miStatus = ModSkipped reas}) mods}
        )
        model
  PayloadDiagnostic mu diag ->
    let sp = diagSpan diag
        dKey = (mu, spanFile sp, spanStartLine sp, spanStartCol sp, spanEndLine sp, spanEndCol sp, diagCode diag, diagMessage diag)
     in if Set.member dKey (bmDiagnosticKeys model)
          then model
          else
            let idx = bmNextDiagIndex model
                rec = DiagnosticRecord mu diag idx
             in model
                  { bmDiagnostics = diag : bmDiagnostics model
                  , bmDiagnosticRecords = rec : bmDiagnosticRecords model
                  , bmDiagnosticKeys = Set.insert dKey (bmDiagnosticKeys model)
                  , bmNextDiagIndex = idx + 1
                  }
  PayloadSlotsChanged busy total ->
    if bmCompleted model
      then model{bmBusySlots = 0, bmTotalSlots = total}
      else model{bmBusySlots = max 0 busy, bmTotalSlots = total}
  PayloadBuildDone outcome counts _wallNs ->
    let settleUnitOnDone u = case uiStatus u of
          UnitBuilding _ ->
            let finalSt = case outcome of
                  BuildSuccess -> UnitCompleted 0
                  BuildFailed -> UnitFailed 1 Nothing
                  BuildCancelled -> UnitStopped
                settleM m = case miStatus m of
                  ModCompiling _ -> case outcome of
                    BuildSuccess -> m{miStatus = ModSkipped "build completed without reported finish"}
                    _ -> m{miStatus = ModInterrupted}
                  _ -> m
             in u
                  { uiStatus = finalSt
                  , uiFinishedNs = case uiFinishedNs u of Just t -> Just t; Nothing -> Just (eventTimestamp ev)
                  , uiModules = Map.map settleM (uiModules u)
                  }
          _ ->
            let hasCompiling = any (\m -> case miStatus m of ModCompiling _ -> True; _ -> False) (Map.elems (uiModules u))
                finalSt = case uiStatus u of
                  UnitPlanned | hasCompiling && outcome /= BuildSuccess -> case outcome of
                    BuildFailed -> UnitFailed 1 Nothing
                    BuildCancelled -> UnitStopped
                    BuildSuccess -> UnitPlanned
                  other -> other
                settleM m = case miStatus m of
                  ModCompiling _ -> case outcome of
                    BuildSuccess -> m{miStatus = ModSkipped "build completed without reported finish"}
                    _ -> m{miStatus = ModInterrupted}
                  _ -> m
             in u
                  { uiStatus = finalSt
                  , uiModules = Map.map settleM (uiModules u)
                  }
        model1 =
          model
            { bmUnits = Map.map settleUnitOnDone (bmUnits model)
            , bmLifecycle = BuildFinished outcome
            , bmBusySlots = 0
            }
        actual = countModulesByStatus model1
        getC k = Map.findWithDefault 0 k actual
        totalReported =
          countDone counts
            + countFailed counts
            + countBlocked counts
            + countNotReached counts
            + countSkipped counts
        mismatches =
          [ label
          | (label, rep, act) <-
              [ ("done", countDone counts, getC "done")
              , ("failed", countFailed counts, getC "failed")
              , ("blocked", countBlocked counts, getC "blocked")
              , ("not_reached", countNotReached counts, getC "not_reached")
              , ("skipped", countSkipped counts, getC "skipped")
              ]
          , totalReported > 0 && rep /= act
          ]
     in if null mismatches
          then model1
          else recordAnomaly ("BuildDone count mismatch for: " <> T.intercalate ", " mismatches) model1
  PayloadLinking uid tgt ->
    model{bmLinking = Map.insert (resolvedUid (UnitId uid) model) tgt (bmLinking model)}
  PayloadOpaque _ stream lines' cls
    | "unrecognised-" `T.isPrefixOf` cls ->
        recordAnomaly ("Unrecognised GHC " <> stream <> " output (" <> cls <> ")") model
    | cls == "cabal-stdout" ->
        model{bmCabalLogs = take 20 (reverse lines' <> bmCabalLogs model)}
    | otherwise -> model
 where
  applyUnitFailure uid code logPath m =
    case resolveUnitRef uid (bmUnits m) of
      Resolved _ u
        | isTerminalUnit (uiStatus u) && case uiStatus u of UnitFailed _ _ -> False; _ -> True ->
            recordAnomaly ("Conflicting terminal event UnitFailed for " <> unUnitId uid) m
      _ ->
        let m1 =
              updateUnitByPkgOrId
                uid
                ( \u ->
                    settleCompiling
                      (eventTimestamp ev)
                      (uiId u)
                      (bmDiagnosticRecords m)
                      u
                        { uiStatus = UnitFailed code logPath
                        , uiFinishedNs = case uiFinishedNs u of Just t -> Just t; Nothing -> Just (eventTimestamp ev)
                        }
                )
                m
            rUid = resolvedUid uid m1
            m2 = case logPath of
              Just p ->
                if Map.member rUid (bmStoreLogs m1)
                  then m1
                  else m1{bmStoreLogs = Map.insert rUid (p, []) (bmStoreLogs m1)}
              Nothing -> m1
            m3 = deriveBlockedAndNotReached uid m2
         in recountBusySlots m3

-- | Cross-package blocking: when a unit fails, cabal will not build any unit
-- that depends on it (directly or transitively) in this run. Those that have
-- not started become 'UnitStopped' and their pending modules 'ModNotReached'.
stopDependents :: UnitId -> BuildModel -> BuildModel
stopDependents failed m =
  let dependents = transitiveDependents (bmUnitDeps m) failed
      stopUnit u = case uiStatus u of
        UnitPlanned ->
          u
            { uiStatus = UnitStopped
            , uiModules = Map.map (\mi -> if miStatus mi == ModPending then mi{miStatus = ModNotReached} else mi) (uiModules u)
            }
        _ -> u
   in m{bmUnits = Map.mapWithKey (\k u -> if Set.member k dependents then stopUnit u else u) (bmUnits m)}

-- | Units that depend on @u@, directly or not (cycle-safe).
transitiveDependents :: Map UnitId [UnitId] -> UnitId -> Set UnitId
transitiveDependents deps u = go Set.empty (Seq.singleton u)
 where
  rdeps = Map.fromListWith (<>) [(d, [k]) | (k, ds) <- Map.toList deps, d <- ds]
  go seen Empty = seen
  go seen (x :<| xs) =
    let new = [y | y <- Map.findWithDefault [] x rdeps, Set.notMember y seen]
     in go (foldl' (flip Set.insert) seen new) (xs <> Seq.fromList new)

-- | Settles compiling modules when a unit fails. Strict diagnostic attribution
-- (Dashboard Rev 1.2): an error diagnostic marks a module 'ModFailed' ONLY when
-- its unit matches (or is unset and only one module matches path) AND the
-- source path uniquely identifies a single module in this unit.
-- Preserves partial timing on compiling modules (phase sum else start-to-failure).
settleCompiling :: Int64 -> UnitId -> [DiagnosticRecord] -> UnitInfo -> UnitInfo
settleCompiling failNs uid recs u =
  let unitErrs =
        [ drPayload r
        | r <- recs
        , diagSeverity (drPayload r) == SeverityError
        , maybe True (== uid) (drUnit r)
        ]
      matchesFile f m =
        let stem = T.unpack (T.replace "." "/" (unModuleName (miName m)))
            raw = T.unpack (unModuleName (miName m))
            sufMatch suf = f == suf || ('/' : suf) `isSuffixOfStr` f
         in (not (null (miSourcePath m)) && miSourcePath m == f)
              || any sufMatch [stem <> ".hs", stem <> ".lhs", stem <> ".hs-boot", raw]
      -- Only attribute errors whose file uniquely matches one module in this unit
      errCounts =
        foldl'
          ( \acc d ->
              case [miName m | m <- Map.elems (uiModules u), matchesFile (spanFile (diagSpan d)) m] of
                [onlyName] -> Map.insertWith (+) onlyName 1 acc
                _ -> acc
          )
          Map.empty
          unitErrs
      settle m = case miStatus m of
        ModCompiling s ->
          let n = Map.findWithDefault 0 (miName m) errCounts
              hasPhases = not (Map.null (miPhases m))
              totalMs = sum (map fst (Map.elems (miPhases m)))
              totalAlloc = sum (map snd (Map.elems (miPhases m)))
              mElapsed = case miStartNs m of
                Just st -> Just (max 0 ((failNs - st) `div` 1000000))
                Nothing | s > 0 -> Just (max 0 ((failNs - s) `div` 1000000))
                _ -> Nothing
              (mDur, durKind)
                | totalMs > 0 = (Just totalMs, DurationPhaseSum)
                | Just e <- mElapsed = (Just e, DurationElapsed)
                | otherwise = (Nothing, DurationUnknown)
              timing =
                ModuleTiming
                  mDur
                  durKind
                  (if hasPhases then Just totalAlloc else Nothing)
                  (if hasPhases then SomePhaseTiming else NoPhaseTiming)
           in m
                { miStatus = if n > 0 then ModFailed n else ModInterrupted
                , miTiming = Just timing
                }
        _ -> m
   in u{uiModules = Map.map settle (uiModules u)}
 where
  isSuffixOfStr a b = reverse a == take (length a) (reverse b)

-- | Recalculates the active busy slots count from compiling modules.
recountBusySlots :: BuildModel -> BuildModel
recountBusySlots model =
  let compilingCount =
        length
          [ ()
          | u <- Map.elems (bmUnits model)
          , m <- Map.elems (uiModules u)
          , case miStatus m of
              ModCompiling _ -> True
              _ -> False
          ]
   in model{bmBusySlots = if bmCompleted model then 0 else compilingCount}

-- | Propagates transitive blocked and not-reached states for pending modules
-- in a failed or stopped unit using non-SOURCE edges (DASH-11, DASH-12).
deriveBlockedAndNotReached :: UnitId -> BuildModel -> BuildModel
deriveBlockedAndNotReached uid =
  updateUnitByPkgOrId
    uid
    ( \u ->
        let mods = uiModules u
            failedMods = [mn | (mn, m) <- Map.toList mods, case miStatus m of ModFailed _ -> True; _ -> False]
            rdeps =
              Map.fromListWith
                (<>)
                [(d, [mn]) | (mn, m) <- Map.toList mods, d <- Set.toList (miDependencies m)]
            -- BFS from failed modules recording the root blocker name for each reachable dependent
            bfs visited Empty = visited
            bfs visited ((cur, rootF) :<| q) =
              let nexts = [(nx, rootF) | nx <- Map.findWithDefault [] cur rdeps, Map.notMember nx visited]
                  visited' = foldl' (\acc (nx, rf) -> Map.insert nx rf acc) visited nexts
               in bfs visited' (q <> Seq.fromList nexts)
            blockedBy = bfs (Map.fromList [(f, f) | f <- failedMods]) (Seq.fromList [(f, f) | f <- failedMods])
            updateStatus m = case miStatus m of
              ModPending -> case Map.lookup (miName m) blockedBy of
                Just blocker -> m{miStatus = ModBlocked blocker}
                Nothing -> m{miStatus = ModNotReached}
              _ -> m
         in u{uiModules = Map.map updateStatus mods}
    )

-- | Folds a list of events sequentially over the model using a strict left fold.
foldEvents :: BuildModel -> [Event] -> BuildModel
foldEvents = foldl' applyEvent

-- | Attaches captured Cabal store dependency failure log lines to the model.
attachStoreLog :: UnitId -> FilePath -> [Text] -> BuildModel -> BuildModel
attachStoreLog uid path rawLines m =
  let capped = reverse (take 20 (reverse rawLines))
   in m{bmStoreLogs = Map.insert uid (path, capped) (bmStoreLogs m)}

-- | Counts modules partitioned by status across all units.
countModulesByStatus :: BuildModel -> Map Text Int
countModulesByStatus model =
  let allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
      tally acc m =
        let key = case miStatus m of
              ModPending -> "pending"
              ModCompiling _ -> "compiling"
              ModDone _ _ -> "done"
              ModSkipped _ -> "skipped"
              ModFailed _ -> "failed"
              ModBlocked _ -> "blocked"
              ModInterrupted -> "interrupted"
              ModNotReached -> "not_reached"
         in Map.insertWith (+) key 1 acc
   in foldl' tally Map.empty allMods

isModuleDone :: ModuleInfo -> Bool
isModuleDone m = case miStatus m of
  ModDone _ _ -> True
  _ -> False

isModuleBlocked :: ModuleInfo -> Bool
isModuleBlocked m = case miStatus m of
  ModBlocked _ -> True
  _ -> False

isModuleNotReached :: ModuleInfo -> Bool
isModuleNotReached m = case miStatus m of
  ModNotReached -> True
  _ -> False

-- | Verifies all 6 named vision invariants and returns structured
-- counterexamples:
--
--   1. @inv1-done-has-reported-finish@: No 'ModDone' without reported finish.
--   2. @inv2-blocked-has-failed-upstream@: Every 'ModBlocked' has a reachable
--      upstream 'ModFailed' module via non-@SOURCE@ edges.
--   3. @inv3-not-reached-in-stopped-unit@: Every 'ModNotReached' occurs only
--      in a 'UnitFailed' or 'UnitStopped' unit.
--   4. @inv4-no-compiling-in-finished-unit-or-build@: No 'ModCompiling'
--      remains in a terminal unit or completed build.
--   5. @inv5-busy-slots-consistent@: @bmBusySlots >= 0@, and @0@ when completed.
--   6. @inv6-diagnostic-records-monotonic@: 'bmDiagnosticRecords' matches
--      'bmDiagnostics' length with strictly positive monotonic arrival indices.
checkModelInvariantsDetailed :: BuildModel -> [InvariantViolation]
checkModelInvariantsDetailed model =
  let units = Map.elems (bmUnits model)
      inv1 =
        [ InvariantViolation "inv1-done-has-reported-finish" (unUnitId (uiId u) <> "/" <> unModuleName (miName m))
        | u <- units
        , m <- Map.elems (uiModules u)
        , isModuleDone m
        , not (miHasReportedFinish m)
        ]
      hasFailedUpstream u startName =
        let mods = uiModules u
            go _ [] = False
            go seen (x : xs)
              | Set.member x seen = go seen xs
              | otherwise = case Map.lookup x mods of
                  Nothing -> go (Set.insert x seen) xs
                  Just mi ->
                    let deps = Set.toList (miDependencies mi)
                        failedHere =
                          any
                            ( \d -> case miStatus <$> Map.lookup d mods of
                                Just (ModFailed _) -> True
                                _ -> False
                            )
                            deps
                     in failedHere || go (Set.insert x seen) (deps <> xs)
         in go Set.empty [startName]
      inv2 =
        [ InvariantViolation "inv2-blocked-has-failed-upstream" (unUnitId (uiId u) <> "/" <> unModuleName (miName m))
        | u <- units
        , m <- Map.elems (uiModules u)
        , isModuleBlocked m
        , not (hasFailedUpstream u (miName m))
        ]
      inv3 =
        [ InvariantViolation "inv3-not-reached-in-stopped-unit" (unUnitId (uiId u) <> "/" <> unModuleName (miName m))
        | u <- units
        , let stopped = case uiStatus u of UnitFailed _ _ -> True; UnitStopped -> True; _ -> False
        , not stopped
        , m <- Map.elems (uiModules u)
        , isModuleNotReached m
        ]
      inv4 =
        [ InvariantViolation "inv4-no-compiling-in-finished-unit" (unUnitId (uiId u) <> "/" <> unModuleName (miName m))
        | u <- units
        , isTerminalUnit (uiStatus u) || bmCompleted model
        , m <- Map.elems (uiModules u)
        , case miStatus m of ModCompiling _ -> True; _ -> False
        ]
      inv5 =
        [ InvariantViolation "inv5-busy-slots-consistent" ("busySlots=" <> T.pack (show (bmBusySlots model)))
        | bmBusySlots model < 0 || (bmCompleted model && bmBusySlots model /= 0)
        ]
      idxs = map drArrivalIndex (bmDiagnosticRecords model)
      strictlyDecreasing xs = and (zipWith (>) xs (drop 1 xs))
      inv6 =
        [ InvariantViolation
            "inv6-diagnostic-records-monotonic"
            ("records=" <> T.pack (show (length (bmDiagnosticRecords model))) <> " diags=" <> T.pack (show (length (bmDiagnostics model))))
        | length (bmDiagnosticRecords model) /= length (bmDiagnostics model)
            || any (<= 0) idxs
            || not (strictlyDecreasing idxs)
        ]
   in inv1 <> inv2 <> inv3 <> inv4 <> inv5 <> inv6

-- | Boolean convenience wrapper over 'checkModelInvariantsDetailed'.
checkModelInvariants :: BuildModel -> Bool
checkModelInvariants = null . checkModelInvariantsDetailed
