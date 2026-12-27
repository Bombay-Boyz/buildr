-- |
-- Module      : Audit.Tufte
-- Description : Tests for Tufte visualisation improvements (audit §7-1..§7-7).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Tufte
  ( tufteTestTree
  ) where

import Audit.Core (stripAnsi)
import Buildr.Caps (TerminalCaps (..), TerminalDimensions (..), defaultCaps)
import Buildr.Core
import Buildr.View.Timeline (TimelineSpan (..), assignLanes, extractTimelineSpans)
import Data.Char (ord)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

tufteTestTree :: TestTree
tufteTestTree = testGroup "tufte"
  [ testCase "§7-1 time-weighted progress bar falls back honestly to count" testWeightedBar
  , testCase "§7-2 blocked progress segment uses quiet stipple, not crosshatch" testQuietStipple
  , testCase "§7-3 sparklines handle empty, flat, ascending, and pure ASCII" testSparklines
  , testCase "§7-4 timeline assigns non-overlapping lanes and obeys ASCII purity" testTimeline
  , testCase "§7-5 mosaic duration channel encodes heights relative to median" testMosaicDuration
  , testCase "§7-7 dashboard marks critical-path rows in the left margin" testCriticalPathMargin
  ]

asciiCaps :: TerminalCaps
asciiCaps = TerminalCaps False False False False False DepthMonochrome GlyphAscii7

testWeightedBar :: IO ()
testWeightedBar = do
  let m1 = mkModuleInfo "A" "u1" (ModDone 100 100) Set.empty True Map.empty
      m2 = mkModuleInfo "B" "u1" ModPending (Set.singleton "A") True Map.empty
      u  = mkUnitInfo "u1" "pkg" (UnitBuilding 0) (Map.fromList [("A", m1), ("B", m2)])
      m  = initialModel { bmUnits = Map.singleton "u1" u }
      fullHist _ mn = case mn of "A" -> Just 100; "B" -> Just 900; _ -> Nothing
      partHist _ mn = case mn of "A" -> Just 100; _ -> Nothing
      byTime  = renderWeightedOverallBar asciiCaps rasikaTheme 10 fullHist m
      byCount = renderWeightedOverallBar asciiCaps rasikaTheme 10 partHist m
  assertBool ("expected (by time) and 1/2, got: " <> T.unpack byTime)
    ("(by time)" `T.isInfixOf` byTime && "1/2" `T.isInfixOf` byTime)
  assertBool ("expected (by count) and 1/2, got: " <> T.unpack byCount)
    ("(by count)" `T.isInfixOf` byCount && "1/2" `T.isInfixOf` byCount)

testQuietStipple :: IO ()
testQuietStipple = do
  let m1 = mkModuleInfo "A" "u1" (ModDone 10 10) Set.empty True Map.empty
      m2 = mkModuleInfo "B" "u1" (ModBlocked "A") (Set.singleton "A") True Map.empty
      m3 = mkModuleInfo "C" "u1" (ModBlocked "A") (Set.singleton "A") True Map.empty
      u  = mkUnitInfo "u1" "pkg" (UnitBuilding 0) (Map.fromList [("A", m1), ("B", m2), ("C", m3)])
      m  = initialModel { bmUnits = Map.singleton "u1" u }
      bar = renderOverallBarThemed rasikaTheme m
  assertBool ("expected stipple ░ and no ╳, got: " <> T.unpack bar)
    ("░" `T.isInfixOf` bar && not ("╳" `T.isInfixOf` bar))

testSparklines :: IO ()
testSparklines = do
  let emptyS = renderSparkline GlyphAscii7 []
      flatU  = renderSparkline (tcGlyphSet defaultCaps) [5, 5, 5]
      ascU   = renderSparkline (tcGlyphSet defaultCaps) [0, 50, 100]
      ascA   = renderSparkline GlyphAscii7 [0, 50, 100]
      isAscii t = T.all (\c -> ord c >= 0x20 && ord c <= 0x7E) t
  assertBool "sparkline checks failed"
    (T.null emptyS
     && T.length flatU == 3
     && T.length ascU == 3
     && (fst <$> T.uncons ascU) == Just '▁'
     && (snd <$> T.unsnoc ascU) == Just '█'
     && isAscii ascA
     && T.length ascA == 3)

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
      outU  = renderTimeline defaultCaps rasikaTheme 60 evs
      outA  = renderTimeline asciiCaps rasikaTheme 60 evs
      emptyOut = renderTimeline asciiCaps rasikaTheme 60 []
      isAscii t = T.all (\c -> c == '\n' || (ord c >= 0x20 && ord c <= 0x7E)) t
  assertBool ("expected 3 spans in 2 lanes, got lanes=" <> show (length lanes))
    (length spans == 3
     && length lanes == 2
     && any tsCritical spans
     && "slot 1" `T.isInfixOf` outU
     && "slot 2" `T.isInfixOf` outU
     && isAscii (stripAnsi outA)
     && isAscii (stripAnsi emptyOut)
     && "no module timing spans" `T.isInfixOf` emptyOut)

testMosaicDuration :: IO ()
testMosaicDuration = do
  let m1 = mkModuleInfo "Fast" "u1" (ModDone 10 100) Set.empty True Map.empty
      m2 = mkModuleInfo "Slow" "u1" (ModDone 500 500) Set.empty True Map.empty
      m3 = mkModuleInfo "Wait" "u1" ModPending Set.empty True Map.empty
      u  = mkUnitInfo "u1" "pkg" (UnitBuilding 0) (Map.fromList [("Fast", m1), ("Slow", m2), ("Wait", m3)])
      m  = initialModel { bmUnits = Map.singleton "u1" u }
      outU = renderMosaicViewWithDuration defaultCaps rasikaTheme (TerminalDimensions 24 80) (Just 100) m
      outA = renderMosaicViewWithDuration asciiCaps rasikaTheme (TerminalDimensions 24 80) (Just 100) m
      isAscii t = T.all (\c -> c == '\n' || (ord c >= 0x20 && ord c <= 0x7E)) t
  assertBool ("mosaic duration channel failed: " <> T.unpack outU)
    ("▁" `T.isInfixOf` outU && "█" `T.isInfixOf` outU && isAscii (stripAnsi outA))

testCriticalPathMargin :: IO ()
testCriticalPathMargin = do
  let m1 = mkModuleInfo "Root" "u1" (ModDone 100 100) Set.empty True Map.empty
      m2 = mkModuleInfo "Leaf" "u1" (ModDone 200 100) (Set.singleton "Root") True Map.empty
      u  = mkUnitInfo "u1" "pkg" (UnitCompleted 0) (Map.fromList [("Root", m1), ("Leaf", m2)])
      m  = initialModel { bmUnits = Map.singleton "u1" u }
      outU = renderDashboard defaultCaps rasikaTheme (TerminalDimensions 30 100) defaultDashboardOptions FinalSuccess m
      outA = renderDashboard asciiCaps rasikaTheme (TerminalDimensions 30 100) defaultDashboardOptions FinalSuccess m
  assertBool ("expected left-margin critical-path marker, got:\n" <> T.unpack outU)
    ("▎" `T.isInfixOf` outU && ">" `T.isInfixOf` outA)
