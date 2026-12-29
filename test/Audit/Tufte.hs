-- |
-- Module      : Audit.Tufte
-- Description : Tests for Tufte visualisation improvements.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Tufte
  ( tufteTestTree
  ) where

import Audit.Core (stripAnsi)
import Buildr.Analytics (buildReport, defaultAnalyticsOptions)
import Buildr.Caps (TerminalCaps (..), defaultCaps)
import Buildr.Cli (CliInvocation (..), Command (..), ReplayOpts (..), partitionCliArgs)
import Buildr.Core
import Data.Char (ord)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

tufteTestTree :: TestTree
tufteTestTree =
  testGroup
    "tufte"
    [ testCase "blocked progress segment uses quiet stipple, not crosshatch" testQuietStipple
    , testCase "sparklines handle empty, flat, ascending, and single sample" testSparklines
    , testCase "timeline assigns non-overlapping lanes and obeys ASCII purity" testTimeline
    , testCase "timeline highlights full dependency critical path and supports --view lanes" testTimelineCriticalChain
    , testCase "failure summary de-duplicates counts into bar + trailing label + first error" testFailureSummaryDedup
    , testCase "text report marks critical-path rows in the left margin" testCriticalPathMargin
    ]

asciiCaps :: TerminalCaps
asciiCaps = TerminalCaps False False False False False DepthMonochrome GlyphAscii7

testQuietStipple :: IO ()
testQuietStipple = do
  let seg = renderSegmentedBar 20 1 2 3
      segA = renderSegmentedBarWithSet GlyphAscii7 20 1 2 3
  assertBool
    ("expected segmented bar stipple ░ and no ╳, got: " <> T.unpack seg)
    ("░" `T.isInfixOf` seg && not ("╳" `T.isInfixOf` seg))
  assertBool
    ("expected ASCII segmented bar stipple . and no X, got: " <> T.unpack segA)
    ("." `T.isInfixOf` segA && not ("X" `T.isInfixOf` segA))

testSparklines :: IO ()
testSparklines = do
  let emptyS = renderBuildSparkline []
      singleS = renderBuildSparkline [5]
      flatU = renderBuildSparkline [5, 5, 5]
      ascU = renderBuildSparkline [0, 50, 100]
  assertBool
    "sparkline checks failed"
    ( T.null emptyS
        && T.null singleS
        && T.length flatU == 3
        && T.length ascU == 2
        && (fst <$> T.uncons ascU) == Just '▁'
        && (snd <$> T.unsnoc ascU) == Just '█'
    )

testTimeline :: IO ()
testTimeline = do
  let evs =
        [ mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady [PlanUnit "u1" "pkg" "0.1" "lib" StyleLocal [] Nothing])
        , mkEvent 2 1_000_000 SrcGhc ValueObserved (PayloadModuleStarted "u1" "A" 1 3 "src/A.hs" "A.o" Nothing)
        , mkEvent 3 2_000_000 SrcGhc ValueObserved (PayloadModuleStarted "u1" "B" 2 3 "src/B.hs" "B.o" Nothing)
        , mkEvent 4 10_000_000 SrcGhc ValueReported (PayloadModuleFinished "u1" "A")
        , mkEvent 5 11_000_000 SrcGhc ValueObserved (PayloadModuleStarted "u1" "C" 3 3 "src/C.hs" "C.o" Nothing)
        , mkEvent 6 30_000_000 SrcGhc ValueReported (PayloadModuleFinished "u1" "B")
        , mkEvent 7 35_000_000 SrcGhc ValueReported (PayloadModuleFinished "u1" "C")
        ]
      spans = extractTimelineSpans evs
      lanes = assignLanes spans
      outU = renderTimeline defaultCaps rasikaTheme 60 evs
      outA = renderTimeline asciiCaps rasikaTheme 60 evs
      emptyOut = renderTimeline asciiCaps rasikaTheme 60 []
      isAscii t = T.all (\c -> c == '\n' || (ord c >= 0x20 && ord c <= 0x7E)) t
  assertBool
    ("expected 3 spans in 2 lanes, got lanes=" <> show (length lanes))
    ( length spans == 3
        && length lanes == 2
        && any tsCritical spans
        && "slot 1" `T.isInfixOf` outU
        && "slot 2" `T.isInfixOf` outU
        && isAscii (stripAnsi outA)
        && isAscii (stripAnsi emptyOut)
        && "no module timing spans" `T.isInfixOf` emptyOut
    )

testTimelineCriticalChain :: IO ()
testTimelineCriticalChain = do
  let evs =
        [ mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady [PlanUnit "u1" "pkg" "0.1" "lib" StyleLocal [] Nothing])
        , mkEvent
            2
            0
            SrcPlan
            ValueReported
            ( PayloadGraphKnown
                "u1"
                [ ModuleNode "A" "src/A.hs" False
                , ModuleNode "B" "src/B.hs" False
                , ModuleNode "Solo" "src/Solo.hs" False
                ]
                [GraphEdge (Just "B") "A" False]
            )
        , mkEvent 3 0 SrcGhc ValueObserved (PayloadModuleStarted "u1" "A" 1 3 "src/A.hs" "A.o" Nothing)
        , mkEvent 4 1_000_000 SrcGhc ValueObserved (PayloadModuleStarted "u1" "Solo" 2 3 "src/Solo.hs" "Solo.o" Nothing)
        , mkEvent 5 15_000_000 SrcGhc ValueReported (PayloadModuleFinished "u1" "A")
        , mkEvent 6 16_000_000 SrcGhc ValueObserved (PayloadModuleStarted "u1" "B" 3 3 "src/B.hs" "B.o" Nothing)
        , mkEvent 7 25_000_000 SrcGhc ValueReported (PayloadModuleFinished "u1" "Solo")
        , mkEvent 8 31_000_000 SrcGhc ValueReported (PayloadModuleFinished "u1" "B")
        ]
      spans = extractTimelineSpans evs
      critMods = [unModuleName (tsModule sp) | sp <- spans, tsCritical sp]
      outU = renderTimeline defaultCaps rasikaTheme 60 evs
      parsed = partitionCliArgs False ["replay", "trace.jsonl", "--view", "lanes"]
      okArg = case parsed of
        InvokeCommand (CmdReplay opts) -> roLanes opts
        _ -> False
  assertBool
    ("expected A->B chain (15+15=30ms > Solo 24ms), got: " <> show critMods)
    (Set.fromList critMods == Set.fromList ["A", "B"] && "critical path" `T.isInfixOf` outU && okArg)

testFailureSummaryDedup :: IO ()
testFailureSummaryDedup = do
  let sp = SourceSpan "src/Bad.hs" 12 3 12 10
      diag = DiagnosticPayload SeverityError (Just 83865) sp ["Couldn't match type Int with Bool"] [] Nothing
      evs =
        [ mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady [PlanUnit "u1" "pkg" "0.1" "lib" StyleLocal [] Nothing])
        , mkEvent 2 1_000_000 SrcGhc ValueObserved (PayloadModuleStarted "u1" "Good" 1 3 "src/Good.hs" "Good.o" Nothing)
        , mkEvent 3 2_000_000 SrcGhc ValueReported (PayloadModuleFinished "u1" "Good")
        , mkEvent 4 3_000_000 SrcGhc ValueObserved (PayloadModuleStarted "u1" "Bad" 2 3 "src/Bad.hs" "Bad.o" Nothing)
        , mkEvent 5 4_000_000 SrcGhc ValueReported (PayloadDiagnostic (Just "u1") diag)
        , mkEvent 6 5_000_000 SrcBuildr ValueDerived (PayloadBuildDone BuildFailed (BuildCounts 1 1 1 0 0) 5_000_000)
        ]
      m = foldEvents initialModel evs
      out = stripAnsi (renderSummaryBlockWithCaps defaultCaps rasikaTheme m 5_000_000)
  assertBool
    ("expected segmented bar, single trailing counts, and First error line, got:\n" <> T.unpack out)
    ( "█" `T.isInfixOf` out
        && "First error: src/Bad.hs:12:3 [GHC-83865]" `T.isInfixOf` out
        && not ("Modules: " `T.isInfixOf` out)
        && not ("Errors: " `T.isInfixOf` out)
        && not ("╳" `T.isInfixOf` out)
    )

testCriticalPathMargin :: IO ()
testCriticalPathMargin = do
  let m1 = mkModuleInfo "Root" "u1" (ModDone 100 100) Set.empty True Map.empty
      m2 = mkModuleInfo "Leaf" "u1" (ModDone 200 100) (Set.singleton "Root") True Map.empty
      u = mkUnitInfo "u1" "pkg" (UnitCompleted 0) (Map.fromList [("Root", m1), ("Leaf", m2)])
      m = initialModel{bmUnits = Map.singleton "u1" u}
      outU = renderBuildReportText defaultCaps (buildReport defaultAnalyticsOptions m)
      outA = renderBuildReportText asciiCaps (buildReport defaultAnalyticsOptions m)
  assertBool
    ("expected left-margin critical-path marker, got:\n" <> T.unpack outU)
    ("▎" `T.isInfixOf` outU && "|" `T.isInfixOf` outA)
