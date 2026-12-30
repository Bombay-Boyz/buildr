-- |
-- Module      : Audit
-- Description : Regression tests for the Nov 2026 technical audit (R-01 .. R-11).
--
-- Dispatches across "Audit.Core", "Audit.Runtime", "Audit.Steps", and
-- "Audit.Hardening" as a named 'TestTree' for @tasty@ (audit M-11).
module Audit
  ( auditTestTree
  ) where

import Audit.Core
import Audit.Export
import Audit.ExtremeStress
import Audit.GhcContract
import Audit.Hardening
import Audit.Runtime
import Audit.Steps
import Audit.Stress
import Audit.Tufte
import Test.QuickCheck (Testable)
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Test.Tasty.QuickCheck (QuickCheckTests (..), testProperty)

auditTestTree :: Maybe Int -> TestTree
auditTestTree qcOverride =
  let check name act = testCase name (act >>= assertBool (name <> " failed"))
      timed name act = localOption (mkTimeout 30_000_000) (check name act)
      qc :: (Testable p) => String -> Int -> p -> TestTree
      qc name n prop =
        let count = maybe n id qcOverride
         in localOption (QuickCheckTests count) (testProperty name prop)
   in testGroup
        "audit"
        [ testGroup
            "regression"
            [ check "R-01 frame stability" runFrameStabilityTest
            , check "R-01 old painter scrolls" runOldPainterScrollsTest
            , check "R-06 unicode width" runUnicodeWidthTests
            , check "R-06 wide boundary" runWideBoundaryTest
            , check "R-09 identity" runIdentityTests
            , check "R-07 strict fold residency" runStrictFoldResidencyTest
            , check "R-11 IPC framing" runIpcFramingTests
            , check "GHC stdout parsing" runGhcStdoutTests
            , check "failed module handling" runFailedModuleTests
            , check "replay unit" runReplayUnitTests
            , check "compare" runCompareTests
            , check "live view" runLiveViewTests
            , check "protocol conformance" runProtocolConformanceTests
            , check "small defects" runSmallDefectTests
            , check "spec examples" runSpecExamplesTest
            , check "estimate" runEstimateTests
            , check "digest" runDigestTests
            , check "concurrent clients" runConcurrentClientsTest
            , check "no location" runNoLocationTest
            , check "multi-package" runMultiPackageTests
            , check "architecture layering" runArchitectureTest
            , check "ASCII units" runAsciiUnitTests
            , check "no-op build" runNoOpTests
            , check "null data" runNullDataTest
            , check "F-29 fps cap" runFpsCapTests
            , check "F-19 timing lines" runTimingLineTests
            , check "F-01 JSON stdout isolation" runJsonStdoutIsolationTests
            , check "F-02 per-run trace file" runPerRunTraceFileTests
            , check "M-02 critical path scale" runCriticalPathScaleTest
            ]
        , testGroup
            "runtime"
            [ timed "F-03/F-04 IPC drain & errors" runIpcDrainAndErrorTests
            , timed "F-21 atomic persistence" runAtomicPersistenceTests
            , timed "F-06 cancellation closure" runCancellationClosureTests
            , timed "F-05 watch races" runWatchRaceTests
            , timed "Step 2A" runStep2ATests
            , timed "Step 2B" runStep2BTests
            , timed "Step 2C" runStep2CTests
            , timed "Step 3A" runStep3ATests
            , timed "Step 3B" runStep3BTests
            , timed "Step 4 Dashboard" runStep4DashboardTests
            , timed "Step 5 packaging/CLI" runStep5Tests
            , timed "H-01 escape-sequence sanitizer" runSanitizeTests
            , timed "M-08 durability & UTF-8 fidelity" runDurabilityTests
            , timed "M-01 async-exception propagation" runAsyncExceptionTests
            , timed "M-02 topo & degraded-edge checks" runCriticalPathEdgeTests
            , timed "M-09 private session dir hardening" runPrivateDirTests
            , timed "FORCE_COLOR/CLICOLOR_FORCE & CVD" runColorEnvAndCvdTests
            , timed "M-07 64-client IPC & platform runtime" runWindowsRuntimeTests
            ]
        , testGroup
            "properties"
            [ qc "R-06 truncateRespectsCells" 500 prop_truncateRespectsCells
            , qc "R-08 lifecycleConsistent" 300 prop_lifecycleConsistent
            , qc "F-29 estimateCpuMatchesTargetFps" 200 prop_estimateCpuMatchesTargetFps
            , qc "F-19 parseTimingLineNoFloor" 200 prop_parseTimingLineNoFloor
            , qc "F-19 parseTimingLineRejectsNegative" 200 prop_parseTimingLineRejectsNegative
            , qc "F-01 outputPlanJsonStdoutIsolated" 100 prop_outputPlanJsonStdoutIsolated
            , qc "F-02 validateTraceTargetsNormalises" 100 prop_validateTraceTargetsNormalises
            , qc "H-01 sanitizeIdempotent" 500 prop_sanitizeIdempotent
            , qc "H-01 onlySgrSurvives" 500 prop_onlySgrSurvives
            , qc "H-01 stripAllNoControls" 500 prop_stripAllNoControls
            , qc "H-01 chunkInvariant" 500 prop_chunkInvariant
            , qc "everyDisplayedNumberTracesToEvents" 1000 prop_everyDisplayedNumberTracesToEvents
            , qc "asciiGlyphSetRendersOnlyAscii" 300 prop_asciiGlyphSetRendersOnlyAscii
            , qc "unicodeGlyphSetUnchanged" 100 prop_unicodeGlyphSetUnchanged
            , qc "frameHeightBoundedByDimensions" 300 prop_frameHeightBoundedByDimensions
            , qc "M-02 criticalPathMatchesBruteForceOnDags" 500 prop_criticalPathMatchesBruteForceOnDags
            , qc "M-02 criticalPathIsRealChain" 500 prop_criticalPathIsRealChain
            , qc "replayStepMatchesFold" 200 prop_replayStepMatchesFold
            , qc "replayStepBackInverts" 200 prop_replayStepBackInverts
            , qc "replayTimingMonotonic" 200 prop_replayTimingMonotonic
            , qc "replayPausedHolds" 100 prop_replayPausedHolds
            ]
        , ghcContractTestTree
        , exportTestTree
        , tufteTestTree
        , stressTestTree qcOverride
        , extremeStressTestTree qcOverride
        ]
