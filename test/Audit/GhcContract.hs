-- |
-- Module      : Audit.GhcContract
-- Description : GHC/Cabal contract-fixture, capability-probe, and output-boundary tests (audit §10).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.GhcContract
  ( ghcContractTestTree
  ) where

import Buildr.Cli.Toolchain
  ( CompilerSupport (..)
  , GhcCapabilities (..)
  , parseGhcInfo
  )
import Buildr.Core
import Buildr.Ghc.Output
  ( GhcOutput (..)
  , GhcOutputAnomalies (..)
  , GhcOutputStream (..)
  , UnrecognisedKind (..)
  , classifyGhcLine
  , recordOutputAnomaly
  , totalOutputAnomalies
  )
import Buildr.Plan (loadPlanJson, parseHiDiffs)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import TestPaths (fixture)

ghcContractTestTree :: TestTree
ghcContractTestTree =
  testGroup
    "ghc-contract"
    [ testCase "GHC 9.10.3 compiling.txt decodes cleanly" testCompilingFixture
    , testCase "GHC 9.10.3 timings.txt decodes with zero unrecognised lines" testTimingsFixture
    , testCase "GHC 9.10.3 diagnostics.jsonl decodes warning, error, and hole" testDiagnosticsFixture
    , testCase "GHC 9.10.3 hi-diff.txt parses cleanly" testHiDiffFixture
    , testCase "Cabal 3.16.1.0 plan.json decodes via loadPlanJson" testPlanJsonFixture
    , testCase "GHC 9.10.3 ghc-info.txt parses capabilities" testGhcInfoFixture
    , testCase "GHC 9.14.1 compiling.txt decodes cleanly" testCompilingFixture914
    , testCase "GHC 9.14.1 timings.txt decodes with zero unrecognised lines" testTimingsFixture914
    , testCase "GHC 9.14.1 diagnostics.jsonl (v1.1) decodes warning flag, error, and hole" testDiagnosticsFixture914
    , testCase "GHC 9.14.1 hi-diff.txt parses cleanly" testHiDiffFixture914
    , testCase "Cabal 3.18.2.0 / GHC 9.14.1 plan.json decodes via loadPlanJson" testPlanJsonFixture914
    , testCase "GHC 9.14.1 ghc-info.txt parses capabilities" testGhcInfoFixture914
    , testCase "parseGhcInfo degrades cleanly on old/unknown/9.14.2 compilers" testCapabilityMatrix
    , testCase "classifyGhcLine flags malformed JSON & timing as OutUnrecognised" testUnrecognisedAnomalies
    , testCase "PayloadOpaque unrecognised-* records model anomaly" testModelOpaqueAnomaly
    ]

testCompilingFixture :: IO ()
testCompilingFixture = do
  p <- fixture "fixtures/ghc/9.10.3/compiling.txt"
  ls <- filter (not . T.null . T.strip) . T.lines <$> TIO.readFile p
  let outs = map (classifyGhcLine GhcStreamStdout) ls
      ok =
        length outs == 2
          && all (\case OutCompiling{} -> True; _ -> False) outs
  assertBool ("expected 2 OutCompiling lines, got: " <> show outs) ok

testTimingsFixture :: IO ()
testTimingsFixture = do
  p <- fixture "fixtures/ghc/9.10.3/timings.txt"
  ls <- filter (not . T.null . T.strip) . T.lines <$> TIO.readFile p
  let outs = map (classifyGhcLine GhcStreamStdout) ls
      unrecs = [r | OutUnrecognised _ r <- outs]
      timings = [(m, ph, ms) | OutTiming m ph ms _ <- outs]
      hasZeroMs = any (\(_, _, ms) -> ms == 0) timings
  assertBool
    ("unrecognised timing lines: " <> show unrecs <> " count=" <> show (length timings) <> " hasZeroMs=" <> show hasZeroMs)
    (null unrecs && not (null timings) && hasZeroMs)

testDiagnosticsFixture :: IO ()
testDiagnosticsFixture = do
  p <- fixture "fixtures/ghc/9.10.3/diagnostics.jsonl"
  ls <- filter (not . T.null . T.strip) . T.lines <$> TIO.readFile p
  let outs = map (classifyGhcLine GhcStreamStderr) ls
      diags = [d | OutDiagnostic d <- outs]
      unrecs = [r | OutUnrecognised _ r <- outs]
      sevs = map diagSeverity diags
      codes = map diagCode diags
  assertBool
    ("expected Warning/Error/Hole diagnostics, got diags=" <> show (length diags) <> " unrecs=" <> show unrecs <> " codes=" <> show codes)
    ( null unrecs
        && length diags == 3
        && SeverityWarning `elem` sevs
        && SeverityError `elem` sevs
        && Just 83865 `elem` codes
        && Just 88464 `elem` codes
    )

testHiDiffFixture :: IO ()
testHiDiffFixture = do
  p <- fixture "fixtures/ghc/9.10.3/hi-diff.txt"
  txt <- TIO.readFile p
  let diffs = parseHiDiffs txt
  assertBool ("expected non-empty hi-diffs from real GHC 9.10.3 output, got: " <> show diffs) (not (null diffs))

testPlanJsonFixture :: IO ()
testPlanJsonFixture = do
  p <- fixture "fixtures/ghc/9.10.3/plan.json"
  res <- loadPlanJson p
  case res of
    Left err -> assertBool ("loadPlanJson failed on cabal 3.16.1.0 fixture: " <> show err) False
    Right units -> assertBool "expected at least 1 unit in plan.json" (not (null units))

testGhcInfoFixture :: IO ()
testGhcInfoFixture = do
  p <- fixture "fixtures/ghc/9.10.3/ghc-info.txt"
  caps <- parseGhcInfo <$> TIO.readFile p
  assertBool
    ("unexpected caps: " <> show caps)
    ( gcVersion caps == "9.10.3"
        && gcSupportsJsonDiags caps
        && gcSupportsTimings caps
        && not (gcSupportsJobserverV2 caps)
        && gcSupport caps == SupportFull
    )

testCompilingFixture914 :: IO ()
testCompilingFixture914 = do
  p <- fixture "fixtures/ghc/9.14.1/compiling.txt"
  ls <- filter (not . T.null . T.strip) . T.lines <$> TIO.readFile p
  let outs = map (classifyGhcLine GhcStreamStdout) ls
      ok =
        length outs == 2
          && all (\case OutCompiling{} -> True; _ -> False) outs
  assertBool ("expected 2 OutCompiling lines (9.14.1), got: " <> show outs) ok

testTimingsFixture914 :: IO ()
testTimingsFixture914 = do
  p <- fixture "fixtures/ghc/9.14.1/timings.txt"
  ls <- filter (not . T.null . T.strip) . T.lines <$> TIO.readFile p
  let outs = map (classifyGhcLine GhcStreamStdout) ls
      unrecs = [r | OutUnrecognised _ r <- outs]
      timings = [(m, ph, ms) | OutTiming m ph ms _ <- outs]
      hasZeroMs = any (\(_, _, ms) -> ms == 0) timings
  assertBool
    ("9.14.1 unrecognised timing lines: " <> show unrecs <> " count=" <> show (length timings) <> " hasZeroMs=" <> show hasZeroMs)
    (null unrecs && not (null timings) && hasZeroMs)

testDiagnosticsFixture914 :: IO ()
testDiagnosticsFixture914 = do
  p <- fixture "fixtures/ghc/9.14.1/diagnostics.jsonl"
  ls <- filter (not . T.null . T.strip) . T.lines <$> TIO.readFile p
  let outs = map (classifyGhcLine GhcStreamStderr) ls
      diags = [d | OutDiagnostic d <- outs]
      unrecs = [r | OutUnrecognised _ r <- outs]
      sevs = map diagSeverity diags
      codes = map diagCode diags
      flags = map diagFlag diags
  assertBool
    ("9.14.1 expected Warning/Error/Hole diagnostics with incomplete-patterns flag, got diags=" <> show (length diags) <> " unrecs=" <> show unrecs <> " codes=" <> show codes <> " flags=" <> show flags)
    ( null unrecs
        && length diags == 3
        && SeverityWarning `elem` sevs
        && SeverityError `elem` sevs
        && Just 62161 `elem` codes
        && Just 83865 `elem` codes
        && Just 88464 `elem` codes
        && Just "incomplete-patterns" `elem` flags
    )

testHiDiffFixture914 :: IO ()
testHiDiffFixture914 = do
  p <- fixture "fixtures/ghc/9.14.1/hi-diff.txt"
  txt <- TIO.readFile p
  let diffs = parseHiDiffs txt
  assertBool ("expected non-empty hi-diffs from real GHC 9.14.1 output, got: " <> show diffs) (not (null diffs))

testPlanJsonFixture914 :: IO ()
testPlanJsonFixture914 = do
  p <- fixture "fixtures/ghc/9.14.1/plan.json"
  res <- loadPlanJson p
  case res of
    Left err -> assertBool ("loadPlanJson failed on cabal 3.18.2.0 / 9.14.1 fixture: " <> show err) False
    Right units -> assertBool "expected at least 1 unit in 9.14.1 plan.json" (not (null units))

testGhcInfoFixture914 :: IO ()
testGhcInfoFixture914 = do
  p <- fixture "fixtures/ghc/9.14.1/ghc-info.txt"
  caps <- parseGhcInfo <$> TIO.readFile p
  assertBool
    ("unexpected 9.14.1 caps: " <> show caps)
    ( gcVersion caps == "9.14.1"
        && gcSupportsJsonDiags caps
        && gcSupportsTimings caps
        && not (gcSupportsJobserverV2 caps)
        && gcSupport caps == SupportFull
    )

testCapabilityMatrix :: IO ()
testCapabilityMatrix = do
  let oldCaps = parseGhcInfo "[(\"Project version\",\"9.8.4\")]"
      v9142 = parseGhcInfo "[(\"Project version\",\"9.14.2\")]"
      weird = parseGhcInfo "not-a-haskell-list"
      unrec = parseGhcInfo "[(\"Project version\",\"dev-custom\")]"
      ok =
        (case gcSupport oldCaps of SupportDegraded _ -> True; _ -> False)
          && not (gcSupportsJsonDiags oldCaps)
          && gcSupport v9142 == SupportFull
          && gcSupportsJsonDiags v9142
          && gcSupportsJobserverV2 v9142
          && (case gcSupport weird of SupportUnknown _ -> True; _ -> False)
          && (case gcSupport unrec of SupportUnknown _ -> True; _ -> False)
  assertBool ("capability matrix failed: " <> show (oldCaps, v9142, weird, unrec)) ok

testUnrecognisedAnomalies :: IO ()
testUnrecognisedAnomalies = do
  let badJson = classifyGhcLine GhcStreamStderr "{\"severity\":\"FutureLevel\",\"code\":999}"
      badTime = classifyGhcLine GhcStreamStdout "WeirdPhase [A]: alloc=abc time=NaN"
      prose = classifyGhcLine GhcStreamStderr "Linking dist/app ..."
      anoms = recordOutputAnomaly UnrecJsonDiagnostic (recordOutputAnomaly UnrecTimingLine mempty)
      ok =
        (case badJson of OutUnrecognised UnrecJsonDiagnostic _ -> True; _ -> False)
          && (case badTime of OutUnrecognised UnrecTimingLine _ -> True; _ -> False)
          && (case prose of OutProse _ -> True; _ -> False)
          && totalOutputAnomalies anoms == 2
          && goaUnrecJson anoms == 1
          && goaUnrecTiming anoms == 1
  assertBool ("unrecognised classification failed: " <> show (badJson, badTime, prose, anoms)) ok

testModelOpaqueAnomaly :: IO ()
testModelOpaqueAnomaly = do
  let m =
        foldEvents
          initialModel
          [ mkEvent 1 100 SrcGhc ValueObserved (PayloadOpaque (Just "u1") "stderr" ["{bad}"] "unrecognised-json")
          , mkEvent 2 200 SrcCabal ValueObserved (PayloadOpaque Nothing "stderr" ["note"] "unknown")
          ]
  assertBool
    ("expected exactly 1 anomaly recorded, got: " <> show (bmAnomalies m))
    (length (bmAnomalies m) == 1)
