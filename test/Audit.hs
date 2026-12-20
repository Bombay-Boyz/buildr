-- |
-- Module      : Audit
-- Description : Regression tests for the Nov 2026 technical audit (R-01 .. R-11).
--
-- Dispatches across "Audit.Core", "Audit.Runtime", "Audit.Steps", and
-- "Audit.Hardening". These run inside the buildr-test executable (see Spec.main).
module Audit
  ( runAuditTests
  ) where

import Audit.Core
import Audit.Hardening
import Audit.Runtime
import Audit.Steps
import System.IO ( hFlush, stdout )
import System.Timeout ( timeout )
import Test.QuickCheck ( isSuccess, quickCheckResult, withNumTests )

runAuditTests :: IO Bool
runAuditTests = do
  putStrLn "Running audit regression tests (R-01 .. R-11)..."
  r1  <- runFrameStabilityTest
  r1b <- runOldPainterScrollsTest
  r6  <- runUnicodeWidthTests
  r6b <- runWideBoundaryTest
  q6  <- isSuccess <$> quickCheckResult (withNumTests 500 prop_truncateRespectsCells)
  r9  <- runIdentityTests
  q8  <- isSuccess <$> quickCheckResult (withNumTests 300 prop_lifecycleConsistent)
  r7  <- runStrictFoldResidencyTest
  r11 <- runIpcFramingTests
  rw  <- runGhcStdoutTests
  rf  <- runFailedModuleTests
  rr  <- runReplayUnitTests
  rc  <- runCompareTests
  rlv <- runLiveViewTests
  rpc <- runProtocolConformanceTests
  rsd <- runSmallDefectTests
  rse <- runSpecExamplesTest
  rest <- runEstimateTests
  rdg <- runDigestTests
  rcc <- runConcurrentClientsTest
  rnl <- runNoLocationTest
  rmp <- runMultiPackageTests
  rar <- runArchitectureTest
  rau <- runAsciiUnitTests
  rno <- runNoOpTests
  rnd <- runNullDataTest
  rfp <- runFpsCapTests
  qfp <- isSuccess <$> quickCheckResult (withNumTests 200 prop_estimateCpuMatchesTargetFps)
  rtm <- runTimingLineTests
  qtm1 <- isSuccess <$> quickCheckResult (withNumTests 200 prop_parseTimingLineNoFloor)
  qtm2 <- isSuccess <$> quickCheckResult (withNumTests 200 prop_parseTimingLineRejectsNegative)
  rf01 <- runJsonStdoutIsolationTests
  qf01 <- isSuccess <$> quickCheckResult (withNumTests 100 prop_outputPlanJsonStdoutIsolated)
  rf02 <- runPerRunTraceFileTests
  qf02 <- isSuccess <$> quickCheckResult (withNumTests 100 prop_validateTraceTargetsNormalises)
  let timed tName act = do
        putStrLn ("  [audit] -> " <> tName)
        hFlush stdout
        res <- timeout 30_000_000 act
        case res of
          Just ok -> do
            putStrLn ("  [audit] <- " <> tName <> ": " <> (if ok then "PASS" else "FAIL"))
            hFlush stdout
            pure ok
          Nothing -> putStrLn ("  " <> tName <> ": TIMED OUT (30s)") >> hFlush stdout >> pure False
  rf03 <- timed "F-03/F-04 IPC drain & errors" runIpcDrainAndErrorTests
  rf21 <- timed "F-21 atomic persistence" runAtomicPersistenceTests
  rf06 <- timed "F-06 cancellation closure" runCancellationClosureTests
  rf05 <- timed "F-05 watch races" runWatchRaceTests
  r2a  <- timed "Step 2A tests" runStep2ATests
  r2b  <- timed "Step 2B tests" runStep2BTests
  r2c  <- timed "Step 2C tests" runStep2CTests
  r3a  <- timed "Step 3A tests" runStep3ATests
  r3b  <- timed "Step 3B tests" runStep3BTests
  r4   <- timed "Step 4 Dashboard tests" runStep4DashboardTests
  r5   <- timed "Step 5 packaging/CLI tests" runStep5Tests
  rh01 <- timed "H-01 escape-sequence sanitizer" runSanitizeTests
  rm08 <- timed "M-08 durability & UTF-8 fidelity" runDurabilityTests
  rm01 <- timed "M-01 async-exception propagation" runAsyncExceptionTests
  rm02 <- timed "M-02 Topo & degraded-edge checks" runCriticalPathEdgeTests
  rm09 <- timed "M-09 private session dir hardening" runPrivateDirTests
  r78  <- timed "§7-8 FORCE_COLOR/CLICOLOR_FORCE & CVD" runColorEnvAndCvdTests
  qh01a <- isSuccess <$> quickCheckResult (withNumTests 500 prop_sanitizeIdempotent)
  qh01b <- isSuccess <$> quickCheckResult (withNumTests 500 prop_onlySgrSurvives)
  qh01c <- isSuccess <$> quickCheckResult (withNumTests 500 prop_stripAllNoControls)
  qh01d <- isSuccess <$> quickCheckResult (withNumTests 500 prop_chunkInvariant)
  qh <- isSuccess <$> quickCheckResult (withNumTests 1000 prop_everyDisplayedNumberTracesToEvents)
  qa1 <- isSuccess <$> quickCheckResult (withNumTests 300 prop_asciiGlyphSetRendersOnlyAscii)
  qa2 <- isSuccess <$> quickCheckResult (withNumTests 100 prop_unicodeGlyphSetUnchanged)
  q59 <- isSuccess <$> quickCheckResult (withNumTests 300 prop_frameHeightBoundedByDimensions)
  rcp <- runCriticalPathScaleTest
  qc1 <- isSuccess <$> quickCheckResult (withNumTests 500 prop_criticalPathMatchesBruteForceOnDags)
  qc2 <- isSuccess <$> quickCheckResult (withNumTests 500 prop_criticalPathIsRealChain)
  qr1 <- isSuccess <$> quickCheckResult (withNumTests 200 prop_replayStepMatchesFold)
  qr2 <- isSuccess <$> quickCheckResult (withNumTests 200 prop_replayStepBackInverts)
  qr3 <- isSuccess <$> quickCheckResult (withNumTests 200 prop_replayTimingMonotonic)
  qr4 <- isSuccess <$> quickCheckResult (withNumTests 100 prop_replayPausedHolds)
  let ok = and [r1, r1b, r6, r6b, q6, r9, q8, r7, r11, rw, rf, rr, rc, rlv, rpc, rsd, rse, rest, rdg, rcc, rnl, rmp, rar, rau, rno, rnd, rfp, qfp, rtm, qtm1, qtm2, rf01, qf01, rf02, qf02, rf03, rf21, rf06, rf05, r2a, r2b, r2c, r3a, r3b, r4, r5, rh01, rm08, rm01, rm02, rm09, r78, qh01a, qh01b, qh01c, qh01d, qh, qa1, qa2, q59, rcp, qc1, qc2, qr1, qr2, qr3, qr4]
  putStrLn ("  Audit regression tests: " <> (if ok then "PASS" else "FAIL"))
  pure ok
