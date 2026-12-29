-- |
-- Module      : Audit.Tier2
-- Description : Regression tests for Tier 2 (D1, D2, D3, D6, D8, D10, R-H14, R-H16, R-M13, IMP-R02).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Tier2
  ( runTier2Tests
  ) where

import Buildr.Compare
  ( BuildSummary (..)
  , loadBuildHistory
  , maxBuildHistoryRecords
  , recordBuildHistory
  , summarizeBuild
  )
import Buildr.Event
  ( BuildCounts (..)
  , BuildOutcome (..)
  , DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , EventPayload (..)
  , EventSource (..)
  , GraphEdge (..)
  , ModuleNode (..)
  , PlanUnit (..)
  , SourceSpan (..)
  , StreamFinality (..)
  , StreamValidationResult (..)
  , UnitId (..)
  , UnitStyle (..)
  , ValueKind (..)
  , encodeEventLine
  , mkEvent
  , parseCabalLifecycleLine
  , parseTimingLineUs
  , validateEventLines
  )
import Buildr.History (emptyHistoryCache, insertTiming, loadHistoryCacheReport, updateHistoryCache, HistoryKey (..))
import Buildr.Model
  ( BuildModel (..)
  , ModuleInfo (..)
  , ModuleStatus (..)
  , UnitInfo (..)
  , UnitStatus (..)
  , checkModelInvariants
  , foldEvents
  , initialModel
  )
import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))

runTier2Tests :: IO Bool
runTier2Tests = do
  let u1 = UnitId "alpha-0.1-inplace"
      u2 = UnitId "beta-0.1-inplace"

      -- D1: Duplicate ModuleFinished preserves first observed elapsed duration
      mD1 =
        foldEvents
          initialModel
          [ mkEvent 1 100_000_000 SrcGhc ValueObserved (PayloadModuleStarted u1 "A" 1 1 "A.hs" "A.o" Nothing)
          , mkEvent 2 102_000_000 SrcGhc ValueReported (PayloadModuleFinished u1 "A")
          , mkEvent 3 9_100_000_000 SrcGhc ValueReported (PayloadModuleFinished u1 "A")
          ]
      d1Ok = case Map.lookup u1 (bmUnits mD1) >>= Map.lookup "A" . uiModules of
        Just mi -> miStatus mi == ModDone 2 0 && checkModelInvariants mD1
        Nothing -> False

      -- D2: Sub-millisecond phase time preserves microseconds
      d2Ok = case parseTimingLineUs "Parser [A]: alloc=1024 time=0.250" of
        Just (ph, ms, us, al) -> ph == "Parser" && ms == 0 && us == 250 && al == 1024
        Nothing -> False

      -- D3: Out-of-order timestamp kept in seq order (never dropped) + anomaly noted
      ev1 = encodeEventLine (mkEvent 1 1000 SrcBuildr ValueObserved (PayloadBuildStarted "0.1" "3.16" "9.10" "-O1" []))
      ev2 = encodeEventLine (mkEvent 2 200 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "alpha" "0.1" "lib" StyleLocal [] Nothing]))
      ev3 = encodeEventLine (mkEvent 3 2000 SrcBuildr ValueDerived (PayloadBuildDone BuildSuccess (BuildCounts 0 0 0 0 0) 1000))
      vrD3 = validateEventLines [ev1, ev2, ev3]
      d3Ok =
        length (svrAcceptedEvents vrD3) == 3
          && svrFinality vrD3 == StreamComplete
          && any ("regression" `T.isInfixOf`) (svrAnomalies vrD3)

      -- R-H16: Missing BuildDone marks stream incomplete
      vrNoDone = validateEventLines [ev1, ev2]
      rh16Ok = case svrFinality vrNoDone of
        StreamIncomplete msg -> "BuildDone" `T.isInfixOf` msg
        StreamComplete -> False

      -- R-H16: Invalid event does not poison sawDone
      evBadDone = encodeEventLine (mkEvent 0 500 SrcBuildr ValueDerived (PayloadBuildDone BuildSuccess (BuildCounts 0 0 0 0 0) 500))
      vrPoison = validateEventLines [ev1, evBadDone]
      rh16NoPoisonOk = case svrFinality vrPoison of
        StreamIncomplete _ -> True
        StreamComplete -> False

      -- D8: Cabal stdout does not create phantom units named library/executable/benchmark
      d8Ok =
        parseCabalLifecycleLine "Installing library in /store/foo" == Nothing
          && parseCabalLifecycleLine "Installing executable foo in /store/bin" == Nothing
          && parseCabalLifecycleLine "Building benchmark bench-1 for demo-0.1.0.0" == Just (PayloadUnitStarted (UnitId "demo-0.1.0.0"))

      -- R-H14 #1: geSource == Nothing does not turn edge into universal dependency
      mGraph =
        foldEvents
          initialModel
          [ mkEvent
              1
              10
              SrcGraph
              ValueReported
              ( PayloadGraphKnown
                  u1
                  [ModuleNode "A" "A.hs" False, ModuleNode "B" "B.hs" False]
                  [GraphEdge Nothing "B" False]
              )
          ]
      rh14GraphOk = case Map.lookup u1 (bmUnits mGraph) >>= Map.lookup "A" . uiModules of
        Just mi -> Set.null (miDependencies mi) && not (null (bmAnomalies mGraph))
        Nothing -> False

      -- R-H14 #5: Duplicate PlanReady preserves live unit state
      mPlan =
        foldEvents
          initialModel
          [ mkEvent 1 10 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "alpha" "0.1" "lib" StyleLocal [] Nothing])
          , mkEvent 2 20 SrcGhc ValueObserved (PayloadUnitStarted u1)
          , mkEvent 3 30 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "alpha" "0.1" "lib" StyleLocal [] Nothing])
          ]
      rh14PlanOk = case Map.lookup u1 (bmUnits mPlan) of
        Just u -> case uiStatus u of UnitBuilding _ -> True; _ -> False
        Nothing -> False

      -- R-H14 #3: Late ModuleFinished cannot overwrite ModFailed
      mTerm =
        foldEvents
          initialModel
          [ mkEvent 1 10 SrcGhc ValueObserved (PayloadModuleStarted u1 "A" 1 1 "A.hs" "A.o" Nothing)
          , mkEvent 2 20 SrcGhc ValueReported (PayloadDiagnostic (Just u1) (DiagnosticPayload SeverityError (Just 83865) (SourceSpan "A.hs" 1 1 1 2) ["boom"] [] Nothing))
          , mkEvent 3 30 SrcCabal ValueObserved (PayloadUnitFailed u1 1 Nothing)
          , mkEvent 4 40 SrcGhc ValueReported (PayloadModuleFinished u1 "A")
          ]
      rh14TermOk = case Map.lookup u1 (bmUnits mTerm) >>= Map.lookup "A" . uiModules of
        Just mi -> case miStatus mi of ModFailed _ -> True; _ -> False
        Nothing -> False

      -- D10 / R-H14 #6: Identical diagnostic kept separately per unit, deduped within same unit
      diagP = DiagnosticPayload SeverityError (Just 6617) (SourceSpan "A.hs" 1 1 1 2) ["err"] [] Nothing
      mDiag =
        foldEvents
          initialModel
          [ mkEvent 1 10 SrcGhc ValueReported (PayloadDiagnostic (Just u1) diagP)
          , mkEvent 2 20 SrcGhc ValueReported (PayloadDiagnostic (Just u1) diagP)
          , mkEvent 3 30 SrcGhc ValueReported (PayloadDiagnostic (Just u2) diagP)
          ]
      d10Ok = length (bmDiagnosticRecords mDiag) == 2 && checkModelInvariants mDiag

      -- D6: Pending modules are NOT counted as upToDate on failed builds
      mFailSum = summarizeBuild "/proj" "9.10.3" "3.16.1.0" "-O1" (Just 4) 100_000_000 (foldEvents initialModel [mkEvent 1 10 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "alpha" "0.1" "lib" StyleLocal [] Nothing]), mkEvent 2 20 SrcGraph ValueReported (PayloadGraphKnown u1 [ModuleNode "A" "A.hs" False] []), mkEvent 3 30 SrcBuildr ValueDerived (PayloadBuildDone BuildFailed (BuildCounts 0 0 0 0 0) 100_000_000)])
      d6Ok = bsUpToDate mFailSum == 0

  -- R-M13 & IMP-R02: Corrupt backup + 50-build ring persistence
  tmp <- getTemporaryDirectory
  (rm13Ok, ringOk) <-
    bracket
      ( do
          let d = tmp </> "buildr-tier2-test"
          createDirectoryIfMissing True d
          pure d
      )
      removeDirectoryRecursive
      $ \d -> do
        let hp = d </> "history.json"
        writeFile hp "{corrupt json"
        (_, mWarn) <- loadHistoryCacheReport hp
        let hk = HistoryKey "/p" "u" "A" "9.10.3" "3.16.1.0" "-O1" (Just 4)
        _ <- updateHistoryCache hp (\_ -> insertTiming hk 42 100 emptyHistoryCache)
        backupExists <- doesFileExist (hp <> ".corrupt")
        let rm13 = backupExists && maybe False (const True) mWarn

        let bhp = d </> "build-history.json"
        forM_ [1 :: Int .. 55] $ \i ->
          recordBuildHistory bhp (summarizeBuild "/proj" "9.10.3" "3.16.1.0" "-O1" (Just 4) (fromIntegral i * 1_000_000) initialModel)
        hist <- loadBuildHistory bhp "/proj"
        let ring = length hist == maxBuildHistoryRecords && case hist of (h0 : _) -> bsWallMs h0 == 6; [] -> False
        pure (rm13, ring)

  let checks =
        [ ("D1 duplicate ModuleFinished preserves first duration", d1Ok)
        , ("D2 parseTimingLineUs preserves microseconds", d2Ok)
        , ("D3 out-of-order timestamp kept in seq order", d3Ok)
        , ("R-H16 missing BuildDone marks stream incomplete", rh16Ok)
        , ("R-H16 invalid BuildDone does not poison sawDone", rh16NoPoisonOk)
        , ("D8 Cabal stdout rejects phantom unit names", d8Ok)
        , ("R-H14 #1 source-less graph edge ignored with anomaly", rh14GraphOk)
        , ("R-H14 #5 duplicate PlanReady preserves live unit", rh14PlanOk)
        , ("R-H14 #3 late ModuleFinished cannot overwrite ModFailed", rh14TermOk)
        , ("D10 per-unit canonical diagnostic dedup", d10Ok)
        , ("D6 failed build counts 0 pending as upToDate", d6Ok)
        , ("R-M13 corrupt history backed up to .corrupt", rm13Ok)
        , ("IMP-R02 50-build history ring caps at 50 keeping newest", ringOk)
        ]
      failed = [nm | (nm, ok) <- checks, not ok]
  if null failed
    then pure True
    else do
      mapM_ (\nm -> putStrLn ("  FAIL [Tier2]: " <> nm)) failed
      pure False
