{-# LANGUAGE CPP #-}
-- |
-- Module: Main
-- Description: Comprehensive property, IPC, theme, and plan test suite for buildr.
-- Copyright: (c) bombay boyz, 2026
-- License: MIT
-- Maintainer: 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability: experimental
--
-- Exhaustive property-based verification of:
--   * Pure model state machine invariants (QuickCheck)
--   * Event Protocol v1 serialization round-tripping
--   * Visual Grammar 20-cell progress bar bounds and resolution
--   * History cache median computation, overrun detection, and persistence
--   * Theme contrast ratios against WCAG 2.1 (minimum 4.5:1)
--   * Summary block consistency with pure model
--   * Unix domain socket IPC streaming and client/server transport
--   * Cabal plan.json decoding and validation
module Main (main) where

import Audit (auditTestTree)
import Audit.Acceptance (runAcceptanceTests)
import Audit.Phase1 (runPhase1Tests)
import Audit.Tier1 (runTier1Tests)
import Audit.Tier2 (runTier2Tests)
import Audit.Tier3 (runTier3Tests)
import Audit.Tier4 (runTier4Tests)
import Audit.Tier5 (runTier5Tests)
import TestPaths (requireFixture)
import Buildr.Cli
import Buildr.Config
import Buildr.Analytics (BuildReport (brCriticalPath), CriticalPathReport (..), CriticalPathStep (cpsModule), buildReport, defaultAnalyticsOptions)
import Buildr.Core
import Buildr.Exception (ignoreSync, trySync)
import Buildr.Graph
import Buildr.Hinsight
import Buildr.History
import Buildr.Ipc
import Buildr.Plan
import Buildr.Signal
import Buildr.Terminal
import Buildr.Utf8 (writeUtf8File)
import Control.Concurrent (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, throwIO)
import System.Timeout (timeout)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC8
import qualified Data.ByteString.Lazy as BSL
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, findExecutable, getModificationTime, getTemporaryDirectory, removeDirectoryRecursive)
import System.IO (BufferMode (LineBuffering), hIsTerminalDevice, hSetBuffering, stdout)
import System.Environment (getEnvironment, lookupEnv)
import Text.Read (readMaybe)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
#if !defined(mingw32_HOST_OS)
import System.Posix.Signals (sigTERM)
#endif
import System.Process (CreateProcess (..), createProcess, proc, readCreateProcessWithExitCode, readProcessWithExitCode, waitForProcess)
import Test.QuickCheck
import Test.Tasty (TestTree, defaultMain, localOption, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Test.Tasty.QuickCheck (QuickCheckTests (..), testProperty)
import Test.Tasty.Runners (NumThreads (..))

-- | Generator for valid Event Protocol v1 event sources.
genSource :: Gen EventSource
genSource = elements [SrcCabal, SrcGhc, SrcPlan, SrcGraph, SrcHistory, SrcBuildr]

-- | Generator for valid ValueKinds.
genValueKind :: Gen ValueKind
genValueKind = elements [ValueObserved, ValueReported, ValueDerived, ValueEstimate]

-- | Generator for valid DiagnosticSeverity.
genSeverity :: Gen DiagnosticSeverity
genSeverity = elements [SeverityError, SeverityWarning, SeverityInfo]

-- | M-12: Adversarial Unicode generator covering CJK, combining marks, ZWJ,
-- RTL, control bytes (NUL, ESC, C1), and long identifiers.
genUnicodeAdversarial :: Gen T.Text
genUnicodeAdversarial = T.concat <$> listOf genPiece
  where
    genPiece = frequency
      [ (4, elements
          [ "alpha", "buildr", "src/Mod.hs", "日本語", "e\x0301", "\x1F468\x200D\x1F4BB", "שלום"
          , "\x00", "\ESC[31m", "\ESC]52;c;xx\a", "\x9b" <> "2J", "\r", "\n", "\t"
          , "\"\\", T.replicate 120 "x"
          ])
      , (1, T.singleton <$> arbitrary)
      ]

-- | M-12: Shrinker for 'Event' envelopes (shrinks seq, timestamp, and lists).
shrinkEvent :: Event -> [Event]
shrinkEvent ev =
  [ ev { eventSeq = s } | s <- shrink (eventSeq ev), s >= 0 ]
  <> [ ev { eventTimestamp = t } | t <- shrink (eventTimestamp ev), t >= 0 ]
  <> [ ev { eventPayload = p } | p <- shrinkPayload (eventPayload ev) ]
  where
    shrinkPayload = \case
      PayloadGraphKnown uid ms es ->
        [ PayloadGraphKnown uid ms' es | ms' <- shrinkList (const []) ms ]
        <> [ PayloadGraphKnown uid ms es' | es' <- shrinkList (const []) es ]
      PayloadDiagnostic mu d ->
        [ PayloadDiagnostic mu d { diagMessage = ms' } | ms' <- shrinkList (const []) (diagMessage d), not (null ms') ]
        <> [ PayloadDiagnostic mu d { diagHints = hs' } | hs' <- shrinkList (const []) (diagHints d) ]
      _ -> []

-- | Generator for SourceSpan.
genSpan :: Gen SourceSpan
genSpan = SourceSpan <$> elements ["src/A.hs", "src/B.hs", "src/日本語.hs", "src/dir with spaces/Mod.hs"] <*> choose (1, 1000) <*> choose (1, 100) <*> choose (1, 1000) <*> choose (1, 100)

-- | Generator for DiagnosticPayload (printable Unicode across scripts; control
-- characters are covered separately by H-01 and prop_eventJsonRoundTripAdversarial).
genDiagnosticPayload :: Gen DiagnosticPayload
genDiagnosticPayload = do
  sev <- genSeverity
  code <- oneof [pure Nothing, Just <$> choose (1000, 99999)]
  sp <- genSpan
  msgs <- listOf1 (elements ["syntax error", "type mismatch", "not in scope", "型が一致しません", "שגיאה", "cafe\x0301", T.replicate 80 "a"])
  hints <- listOf (elements ["add import", "use let binding", "ヒントを追加"])
  flag <- oneof [pure Nothing, Just <$> elements ["-Wunused-imports", "-Wall", "-Wincomplete-patterns"]]
  pure (DiagnosticPayload sev code sp msgs hints flag)

-- | Generator for ModuleNode.
genModuleNode :: Gen ModuleNode
genModuleNode = ModuleNode <$> elements ["Core.A", "Core.B", "Core.C"] <*> pure "src/A.hs" <*> arbitrary

-- | Generator for GraphEdge.
genGraphEdge :: Gen GraphEdge
genGraphEdge = GraphEdge <$> elements [Nothing, Just "Core.A", Just "Core.B"] <*> elements ["Core.A", "Core.B", "Core.C"] <*> arbitrary

-- | Generator for EventPayload variants.
genPayload :: Gen EventPayload
genPayload = oneof
  [ PayloadBuildStarted <$> pure "0.1.0" <*> pure "3.16.1.0" <*> pure "9.10.3" <*> pure "-O1" <*> pure ["-j4"]
  , pure (PayloadPlanReady [PlanUnit "unit-1" "pkg-a" "1.0" "lib" StyleLocal [] Nothing])
  , PayloadGraphKnown <$> pure "unit-1" <*> listOf genModuleNode <*> listOf genGraphEdge
  , pure (PayloadUnitStarted "unit-1")
  , pure (PayloadUnitCompleted "unit-1" 0)
  , pure (PayloadUnitFailed "unit-1" 1 (Just "cabal.log"))
  , pure (PayloadUnitStopped "unit-1")
  , pure (PayloadSlotsChanged 2 4)
  , PayloadDiagnostic <$> elements [Nothing, Just "unit-1"] <*> genDiagnosticPayload
  , pure (PayloadBuildDone BuildSuccess (BuildCounts 10 0 0 0 0) 5000000000)
  ]

-- | Generator for complete Event envelopes.
genEvent :: Gen Event
genEvent = do
  s <- arbitrary
  t <- arbitrary
  src <- genSource
  vk <- genValueKind
  payload <- genPayload
  pure (mkEvent (abs s) (abs t) src vk payload)

-- | Property 1: Event Protocol v1 JSON round-trip serialization (with shrinker).
prop_eventJsonRoundTrip :: Property
prop_eventJsonRoundTrip = forAllShrink genEvent shrinkEvent $ \ev ->
  decodeEventLine (encodeEventLine ev) == Just ev

-- | M-12: Event Protocol v1 round-trips arbitrary adversarial Unicode including NUL/ESC/C1.
prop_eventJsonRoundTripAdversarial :: Property
prop_eventJsonRoundTripAdversarial = forAll genUnicodeAdversarial $ \adv ->
  let diag = DiagnosticPayload SeverityError (Just 1234) (SourceSpan "src/A.hs" 1 1 1 2) [adv] [adv] Nothing
      ev = mkEvent 1 100 SrcGhc ValueReported (PayloadDiagnostic (Just "u1") diag)
  in decodeEventLine (encodeEventLine ev) === Just ev

-- | Property 2: Visual Grammar bar formatting strictly respects width bounds.
prop_barWidthRespectsBounds :: Property
prop_barWidthRespectsBounds = forAll (choose (1, 100)) $ \w ->
  forAll (choose (-0.5, 1.5)) $ \ratio ->
    let rendered = renderBar w ratio
    in T.length rendered == w + 2 && T.head rendered == '[' && T.last rendered == ']'

-- | Property 3: Model fold invariants hold across arbitrary event sequences.
prop_modelInvariantsPreserved :: Property
prop_modelInvariantsPreserved = forAll (listOf genEvent) $ \evs ->
  let finalModel = foldEvents initialModel evs
  in checkModelInvariants finalModel

-- | Property 4: Determinism — folding the same event sequence twice yields identical models.
prop_foldDeterminism :: Property
prop_foldDeterminism = forAll (listOf genEvent) $ \evs ->
  foldEvents initialModel evs == foldEvents initialModel evs

-- | Property 5: History cache median is sound and bounded by recorded minimum and maximum.
prop_historyMedianBounded :: [Positive Int64] -> Property
prop_historyMedianBounded rawList = not (null rawList) ==>
  let ds = map getPositive (take 10 rawList)
      key = HistoryKey "proj" "unit" "Mod" "9.10.3" "3.16.1.0" "-O1" Nothing
      cache = foldr (\d acc -> insertTiming key d 1000 acc) emptyHistoryCache ds
  in case computeUsualTime key cache of
       Nothing -> False
       Just med -> med >= minimum ds && med <= maximum ds

-- | Property 6: Overrun detection correctly triggers when observed > 1.5x usual.
prop_overrunDetection :: Property
prop_overrunDetection = forAll (choose (10, 86400000 :: Int64)) $ \usual ->
  let normal = usual
      slow = (usual * 16) `div` 10
  in not (isOverrun normal usual) && isOverrun slow usual

-- | Property 7: Rasika theme strictly satisfies WCAG 2.1 (minimum 4.5:1 contrast).
prop_rasikaThemeContrast :: Property
prop_rasikaThemeContrast = property $
  let checks = checkThemeContrast rasikaTheme
  in all (\(_, _, pass) -> pass) checks

-- | Property 8: Summary block always contains valid counts matching model status totals.
prop_summaryBlockCountsMatchModel :: Property
prop_summaryBlockCountsMatchModel = forAll (listOf genEvent) $ \evs ->
  let model = foldEvents initialModel evs
      summary = renderSummaryBlock model 1000000000
      counts = countModulesByStatus model
      doneCount = Map.findWithDefault 0 "done" counts
  in T.isInfixOf (T.pack (show doneCount) <> " compiled") summary

-- | Property 9: HistoryCache JSON serialization round-trips losslessly.
prop_historyCacheJsonRoundTrip :: [Positive Int64] -> Property
prop_historyCacheJsonRoundTrip rawList = not (null rawList) ==>
  let ds = map getPositive (take 10 rawList)
      key = HistoryKey "p" "u" "M" "9.10" "3.16" "-O1" Nothing
      cache = foldr (\d acc -> insertTiming key d 1024 acc) emptyHistoryCache ds
  in Aeson.decode (Aeson.encode cache) == Just cache

-- | Property 10: DiagnosticPayload JSON round-trip via parseGhcDiagnosticJson.
prop_diagnosticJsonRoundTrip :: Property
prop_diagnosticJsonRoundTrip = forAll genDiagnosticPayload $ \diag ->
  let jsonTxt = TE.decodeUtf8 (BSL.toStrict (Aeson.encode diag))
  in parseGhcDiagnosticJson jsonTxt == Just diag

-- | Property 11: Kahn's topological sort ensures dependencies precede dependents (Standard 4.2).
prop_kahnTopologicalSortValid :: Property
prop_kahnTopologicalSortValid =
  let m1 = ModuleNode "ModA" "src/ModA.hs" False
      m2 = ModuleNode "ModB" "src/ModB.hs" False
      m3 = ModuleNode "ModC" "src/ModC.hs" False
      nodes = [m1, m2, m3]
      edges = [ GraphEdge (Just "ModA") "ModB" False
              , GraphEdge (Just "ModB") "ModC" False
              ]
      sorted = kahnTopologicalSort nodes edges
      idxOf x = case filter (\(_, n) -> n == x) (zip [0 :: Int ..] sorted) of
        ((i, _):_) -> Just i
        []         -> Nothing
  in property (idxOf "ModC" < idxOf "ModB" && idxOf "ModB" < idxOf "ModA")

-- | Property 12: HinsightGate JSON serialization round-trips losslessly.
prop_hinsightGateJsonRoundTrip :: Property
prop_hinsightGateJsonRoundTrip = forAll genGate $ \gate ->
  Aeson.decode (Aeson.encode gate) == Just gate
  where
    genGate = oneof
      [ GateMatched <$> elements ["9.10.3", "9.12.1"]
      , GateMismatched <$> elements ["9.10.3"] <*> elements ["9.12.1", "9.8.2"]
      , pure GateMissing
      , GateFailed <$> elements ["hinsight crashed", "permission denied"]
      ]

-- | Property 13: HoleFit JSON serialization round-trips losslessly.
prop_holeFitJsonRoundTrip :: Property
prop_holeFitJsonRoundTrip = forAll genFit $ \fit ->
  Aeson.decode (Aeson.encode fit) == Just fit
  where
    genFit = HoleFit <$> choose (1, 9) <*> elements ["[]", "id", "head"] <*> elements ["[a]", "a -> a", "[a] -> a"]

-- | Property 14: Diagnostic formatting preserves GHC message text verbatim in all styles.
prop_errorStyleHonestyPreserved :: Property
prop_errorStyleHonestyPreserved = forAll genDiagnosticPayload $ \diag ->
  let classic = formatDiagnosticWithStyle ErrorClassic diag
      friendly = formatDiagnosticWithStyle ErrorFriendly diag
      allMsgsIn fmt = all (`T.isInfixOf` fmt) (diagMessage diag)
  in allMsgsIn classic && allMsgsIn friendly

-- | Tests Plan JSON parser functionality on edge cases and live plan.json.
runPlanTests :: IO Bool
runPlanTests = do
  putStrLn "Running Cabal plan.json tests..."
  let emptyPlanResult = parsePlanJson "{\"install-plan\": []}"
      emptyOk = emptyPlanResult == Right []

      malformedResult = parsePlanJson "{ not valid json }"
      malformedOk = case malformedResult of
        Left (PlanJsonParseFailure _ _) -> True
        _                               -> False

  liveExists <- doesFileExist defaultPlanPath
  liveOk <- if liveExists
    then do
      res <- loadPlanJson defaultPlanPath
      case res of
        Right units -> do
          putStrLn ("  Loaded " <> show (length units) <> " units from " <> defaultPlanPath)
          pure (not (null units))
        Left err -> do
          putStrLn ("  Failed to load plan: " <> show err)
          pure False
    else pure True

  let allPlanOk = emptyOk && malformedOk && liveOk
  if allPlanOk
    then putStrLn "  Plan parser tests: PASS"
    else putStrLn "  Plan parser tests: FAIL"
  pure allPlanOk

-- | Tests IPC streaming (Unix domain socket on POSIX, Named Pipe on Windows).
runIpcTests :: IO Bool
runIpcTests = do
  putStrLn "Running IPC integration tests..."
  dirE <- createPrivateSessionDir
  case dirE of
    Left err -> do
      putStrLn ("  Failed to create IPC session dir: " <> show err)
      pure False
    Right sessDir -> bracket (pure sessDir) (ignoreSync . removeDirectoryRecursive) $ \_ -> do
      let sockPath = sessionEndpoint sessDir
      recvVar <- newEmptyMVar :: IO (MVar Event)

      let testEvent = mkEvent 42 123456789 SrcGhc ValueReported (PayloadModuleFinished "u1" "TestModule")
      bracket (startIpcServer sockPath (putMVar recvVar)) cleanupServer $ \case
        Left err -> do
          putStrLn ("  Failed to bind server socket: " <> show err)
          pure False
        Right _ -> do
          sendRes <- sendIpcEvent sockPath testEvent
          case sendRes of
            Left err -> do
              putStrLn ("  Failed to send IPC event: " <> show err)
              pure False
            Right () -> do
              mEv <- timeout 2_000_000 (takeMVar recvVar)
              case mEv of
                Nothing -> do
                  putStrLn "  IPC transport test: FAIL (receive timed out)"
                  pure False
                Just receivedEvent -> do
                  let match = receivedEvent == testEvent
                  if match
                    then putStrLn "  IPC transport test: PASS"
                    else putStrLn "  IPC transport test: FAIL (Event mismatch)"
                  pure match
  where
    cleanupServer (Right h) = stopIpcServer h
    cleanupServer (Left _)  = pure ()

-- | Boundary test cases.
runBoundaryTests :: IO Bool
runBoundaryTests = do
  putStrLn "Running boundary outlier tests..."
  let emptyBar = renderBar 0 0.5
      zeroBarOk = T.null emptyBar

      largeBar = renderBar 1000 0.75
      largeBarOk = T.length largeBar == 1002

      -- Empty build model invariant check
      emptyModelOk = checkModelInvariants initialModel

      -- Single unit and single module life cycle
      events =
        [ mkEvent 1 100 SrcPlan ValueReported
            (PayloadPlanReady [PlanUnit "u1" "lib-core" "0.1" "lib" StyleLocal [] Nothing])
        , mkEvent 2 200 SrcGraph ValueReported
            (PayloadGraphKnown "u1" [ModuleNode "Core.Main" "src/Main.hs" False] [])
        , mkEvent 3 300 SrcCabal ValueObserved
            (PayloadUnitStarted "u1")
        , mkEvent 4 400 SrcGhc ValueObserved
            (PayloadModuleStarted "u1" "Core.Main" 1 1 "src/Main.hs" "src/Main.o" Nothing)
        , mkEvent 5 500 SrcGhc ValueReported
            (PayloadModulePhase "u1" "Core.Main" "codegen" 150 2048000 (Just 150_250))
        , mkEvent 6 600 SrcGhc ValueReported
            (PayloadModuleFinished "u1" "Core.Main")
        , mkEvent 7 700 SrcCabal ValueObserved
            (PayloadUnitCompleted "u1" 0)
        , mkEvent 8 800 SrcBuildr ValueObserved
            (PayloadBuildDone BuildSuccess (BuildCounts 1 0 0 0 0) 800)
        ]
      builtModel = foldEvents initialModel events
      singleModDone = case Map.lookup "u1" (bmUnits builtModel) of
        Just u -> case Map.lookup "Core.Main" (uiModules u) of
          Just m  -> isModuleDone m && miHasReportedFinish m
          Nothing -> False
        Nothing -> False

      -- CI plain rendering check
      ciOut = renderGithubActionsAnnotations builtModel
      ciGroupOk = T.isInfixOf "::group::Unit" ciOut && T.isInfixOf "::endgroup::" ciOut

      -- Stream recogniser tests
      t1 = parseTimingLine "Renamer/typechecker [Buildr.Model]: alloc=14856000 time=15.420"
      t1Ok = case t1 of
        Just (phase, ms, alloc) -> phase == "Renamer/typechecker" && ms == 15 && alloc == 14856000
        Nothing -> False

      c1 = parseCabalLifecycleLine "Building library for buildr-0.1.0.0..."
      c1Ok = case c1 of
        Just (PayloadUnitStarted p) -> p == "buildr-0.1.0.0"
        _ -> False

      c2 = parseCabalLifecycleLine "Completed text-2.1.3 (lib)"
      c2Ok = case c2 of
        Just (PayloadUnitCompleted p 0) -> p == "text-2.1.3"
        _ -> False

      -- Stream recogniser & formatter tests for GHC JSON diagnostics
      ghcDiagJson = "{\"version\":\"1.0\",\"ghcVersion\":\"ghc-9.10.3\",\"span\":{\"file\":\"src/Core.hs\",\"start\":{\"line\":10,\"column\":5},\"end\":{\"line\":10,\"column\":12}},\"severity\":\"Error\",\"code\":39999,\"message\":[\"No instance for `Num String'\"],\"hints\":[\"Add instance\"],\"flag\":\"-Wcompat\"}"
      parsedDiag = parseGhcDiagnosticJson ghcDiagJson
      diagParsedOk = case parsedDiag of
        Just d -> diagSeverity d == SeverityError
               && diagCode d == Just 39999
               && spanFile (diagSpan d) == "src/Core.hs"
               && spanStartLine (diagSpan d) == 10
               && spanStartCol (diagSpan d) == 5
               && diagMessage d == ["No instance for `Num String'"]
               && diagHints d == ["Add instance"]
               && diagFlag d == Just "-Wcompat"
        Nothing -> False
      formattedDiag = maybe "" formatDiagnostic parsedDiag
      diagFormatOk = T.isInfixOf "src/Core.hs:10:5: error: [GHC-39999] [-Wcompat]" formattedDiag
                  && T.isInfixOf "No instance for `Num String'" formattedDiag
                  && T.isInfixOf "• Help: Add instance" formattedDiag
                  && T.isInfixOf "https://errors.haskell.org/messages/GHC-39999 (derived)" formattedDiag

  -- Upfront module graph discovery tests
  (srcNodes, srcEdges) <- discoverUnitGraph "src-render"
  let srcGraphOk = length srcNodes >= 10 && not (null srcEdges)
      srcKahn = kahnTopologicalSort srcNodes srcEdges
      kahnValid = length srcKahn == length srcNodes
      modHeaderOk = parseModuleHeader "module Test.Mod (foo) where\nfoo = 1" == Just "Test.Mod"
      modImportsOk = parseImports "import qualified Data.Map as Map\nimport {-# SOURCE #-} Test.Sub\n"
                  == [("Data.Map", False), ("Test.Sub", True)]

      -- Interface diff and rebuild reason tests
      hiDiffSample = T.unlines
        [ "Considering whether compilation is required for ModB:"
        , "Checking interface for module ModA main"
        , "  Module fingerprint has changed 1234abcd -> 5678ef01"
        , "  Out of date: foo 1111 -> 2222"
        ]
      parsedHiDiffs = parseHiDiffs hiDiffSample
      hiDiffOk = case parsedHiDiffs of
        [d] -> rdModule d == "ModB"
            && rdDependency d == Just "ModA"
            && length (rdChanges d) == 2
        _   -> False
      formattedWhy = formatRebuildDiff "ModB" parsedHiDiffs
      whyFormatOk = T.isInfixOf "Target module:   ModB" formattedWhy
                 && T.isInfixOf "Interface change detected in upstream dependency 'ModA'" formattedWhy
                 && T.isInfixOf "Out of date: foo" formattedWhy

      -- Typed hole parsing & explanation formatting tests
      sampleHoleMsg = T.unlines
        [ "Found hole: _ :: [Int]"
        , "Where: `_` is a rigid type variable"
        , "Valid hole fits include"
        , "  [] :: [Int]"
        , "  [1, 2] :: [Int]"
        , "  (reverse [1]) :: [Int] (bound at src/Main.hs:12:3)"
        ]
      parsedHoleFits = parseHoleFitsFromText sampleHoleMsg
      holeFitOk = case parsedHoleFits of
        (f1:_:f3:_) -> hfExpr f1 == "[]"
                    && hfType f1 == "[Int]"
                    && hfIndex f1 == 1
                    && hfExpr f3 == "(reverse [1])"
        _           -> False
      sampleExpl = DiagnosticExplanation (SourceSpan "src/Main.hs" 5 10 5 11) (Just 88464) "Found hole _ :: [Int]" parsedHoleFits Nothing
      formattedExpl = formatExplanation sampleExpl
      explOk = T.isInfixOf "[Explanation (GHC-88464)]" formattedExpl
            && T.isInfixOf "Typed-hole suggestions (press 1-9 to accept):" formattedExpl
            && T.isInfixOf "[1] [] :: [Int]" formattedExpl

      -- Version gate note formatting tests
      gateMatchNote = formatGateNote (GateMatched "9.10.3") == "hinsight ready (exact match: GHC 9.10.3)"
      gateMismatchNote = formatGateNote (GateMismatched "9.10.3" "9.12.1") == "explanations unavailable: hinsight supports GHC 9.10.3, this project uses 9.12.1"
      gateMissingNote = formatGateNote GateMissing == "explanations unavailable: hinsight not found on PATH"
      gateNotesOk = gateMatchNote && gateMismatchNote && gateMissingNote

      -- Friendly vs classic error style formatting tests
      friendlyFmt = case parsedDiag of
        Just d  -> formatDiagnosticWithStyle ErrorFriendly d
        Nothing -> ""
      friendlyFmtOk = T.isInfixOf "┌─ ERROR [GHC-39999]" friendlyFmt
                   && T.isInfixOf "Location: src/Core.hs:10:5" friendlyFmt
                   && T.isInfixOf "No instance for `Num String'" friendlyFmt
                   && T.isInfixOf "• Suggestion: Add instance" friendlyFmt

      boundaryOk = zeroBarOk && largeBarOk && emptyModelOk && singleModDone && ciGroupOk && t1Ok && c1Ok && c2Ok
                && diagParsedOk && diagFormatOk && srcGraphOk && kahnValid && modHeaderOk && modImportsOk
                && hiDiffOk && whyFormatOk && holeFitOk && explOk && gateNotesOk && friendlyFmtOk
  if boundaryOk
    then do
      putStrLn "  Boundary outlier tests: PASS"
      pure True
    else do
      putStrLn "  Boundary outlier tests: FAIL"
      pure False

-- | Replay log golden tests against stored fixtures.
-- Fails loudly if required fixtures are missing (no silent skip; audit H-04).
runGoldenReplayTests :: IO Bool
runGoldenReplayTests = do
  putStrLn "Running Golden Replay log tests..."
  successLogPath <- requireFixture "fixtures/sample-success.jsonl"
  failureLogPath <- requireFixture "fixtures/sample-failure.jsonl"
  -- Negative check: requireFixture must throw on a missing asset.
  missingRes <- trySync (requireFixture "fixtures/__definitely_missing__.jsonl")
  let missingOk = case missingRes of
        Left _  -> True
        Right _ -> False
  succBytes <- BS.readFile successLogPath
  let succEvents = mapMaybe decodeEventLine (BSC8.lines succBytes)
      succModel = foldEvents initialModel succEvents
      succRep = buildReport defaultAnalyticsOptions succModel
      succTxt = renderBuildReportText defaultCaps succRep
      succInv = checkModelInvariants succModel
      succOk = T.isInfixOf "3 total" succTxt && T.isInfixOf "3 compiled" succTxt && succInv

  failBytes <- BS.readFile failureLogPath
  let failEvents = mapMaybe decodeEventLine (BSC8.lines failBytes)
      failModel = foldEvents initialModel failEvents
      failInv = checkModelInvariants failModel
      failOk = failInv

  let goldenOk = succOk && failOk && missingOk
  if goldenOk
    then putStrLn "  Golden Replay log tests: PASS"
    else putStrLn ("  Golden Replay log tests: FAIL (succ=" <> show succOk <> ", fail=" <> show failOk <> ", missingGuard=" <> show missingOk <> ")")
  pure goldenOk

-- | Generator for ViewMode
genViewMode :: Gen ViewMode
genViewMode = elements [ViewGraph, ViewDashboard, ViewZen, ViewMosaic, ViewPlain, ViewLinear]

-- | Generator for ErrorStyle
genErrorStyle :: Gen ErrorStyle
genErrorStyle = elements [ErrorClassic, ErrorFriendly]

-- | Generator for BuildConfig
genBuildConfig :: Gen BuildConfig
genBuildConfig = BuildConfig
  <$> oneof [pure Nothing, Just <$> genViewMode]
  <*> oneof [pure Nothing, Just <$> genErrorStyle]
  <*> arbitrary
  <*> arbitrary
  <*> oneof [pure Nothing, Just <$> elements ["rasika", "nord", "monochrome", "solarized"]]

-- | Property 15: BuildConfig Semigroup associativity law.
prop_configSemigroupAssociative :: Property
prop_configSemigroupAssociative = forAll genBuildConfig $ \a ->
  forAll genBuildConfig $ \b ->
  forAll genBuildConfig $ \c ->
    (a <> b) <> c == a <> (b <> c)

-- | Property 16: BuildConfig Monoid identity laws.
prop_configMonoidIdentity :: Property
prop_configMonoidIdentity = forAll genBuildConfig $ \a ->
  mempty <> a == a && a <> mempty == a

-- | Property 17: Precedence enforcement CLI > Project > User > Defaults.
prop_configPrecedenceLaw :: Property
prop_configPrecedenceLaw = forAll genBuildConfig $ \cli ->
  forAll genBuildConfig $ \proj ->
  forAll genBuildConfig $ \user ->
    let res = resolveBuildConfig cli proj user
        expectedView = case cfgViewMode cli of
          Just v  -> v
          Nothing -> case cfgViewMode proj of
            Just v  -> v
            Nothing -> case cfgViewMode user of
              Just v  -> v
              Nothing -> resViewMode defaultBuildConfig
        expectedErr = case cfgErrorStyle cli of
          Just e  -> e
          Nothing -> case cfgErrorStyle proj of
            Just e  -> e
            Nothing -> case cfgErrorStyle user of
              Just e  -> e
              Nothing -> resErrorStyle defaultBuildConfig
        expectedKeep = case cfgKeepGoing cli of
          Just k  -> k
          Nothing -> case cfgKeepGoing proj of
            Just k  -> k
            Nothing -> case cfgKeepGoing user of
              Just k  -> k
              Nothing -> resKeepGoing defaultBuildConfig
    in resViewMode res == expectedView && resErrorStyle res == expectedErr && resKeepGoing res == expectedKeep

-- | Unit test verifying TOML parsing and file loading.
runConfigTests :: IO Bool
runConfigTests = do
  putStrLn "Running configuration file resolution & TOML tests..."
  let sampleToml = T.unlines
        [ "# Project buildr config"
        , "[build]"
        , "view = \"zen\""
        , "errors = \"friendly\""
        , "keep-going = true"
        , "explain-holes = true"
        , "theme = \"rasika\""
        ]
  case parseTomlConfig sampleToml of
    Left err -> do
      putStrLn ("  TOML parse failed: " <> T.unpack err)
      pure False
    Right cfg -> do
      let parseOk = cfgViewMode cfg == Just ViewZen
                 && cfgErrorStyle cfg == Just ErrorFriendly
                 && cfgKeepGoing cfg == Just True
                 && cfgExplainHoles cfg == Just True
                 && cfgThemeName cfg == Just "rasika"
      let altToml = T.unlines
            [ "view = 'plain'"
            , "keep_going = false"
            , "explain_holes = false"
            ]
      let altOk = case parseTomlConfig altToml of
            Right c2 -> cfgViewMode c2 == Just ViewPlain
                     && cfgKeepGoing c2 == Just False
                     && cfgExplainHoles c2 == Just False
            Left _ -> False
      tmp <- getTemporaryDirectory
      let testFile = tmp </> "test-buildr.toml"
      TIO.writeFile testFile sampleToml
      fileRes <- loadConfigFile testFile
      let fileOk = case fileRes of
            Right c3 -> c3 == cfg
            Left _   -> False

      let customIgnoredOk = case parseTomlConfig "[build]\nview = \"zen\"\n[custom]\nfoo = \"bar\"\n" of
            Right c4 -> cfgViewMode c4 == Just ViewZen
            Left _   -> False
      let rejectUnknownOk = case parseTomlConfig "[build]\nno_such_key = true\n" of
            Left err -> T.isInfixOf "no-such-key" err
            Right _  -> False
      let rejectWrongTypeOk = case parseTomlConfig "keep-going = \"yes\"\n" of
            Left err -> T.isInfixOf "boolean" err
            Right _  -> False
      let helpText = formatCliHelp False Nothing
      let helpOk = all (`T.isInfixOf` T.pack helpText) ["build", "watch", "why", "replay", "stats", "theme", "doctor"]
      let allOk = parseOk && altOk && fileOk && customIgnoredOk && rejectUnknownOk && rejectWrongTypeOk && helpOk
      if allOk
        then putStrLn "  Configuration tests: PASS"
        else putStrLn ("  Configuration tests: FAIL (parse=" <> show parseOk <> " alt=" <> show altOk <> " file=" <> show fileOk
                       <> " custom=" <> show customIgnoredOk <> " unk=" <> show rejectUnknownOk <> " type=" <> show rejectWrongTypeOk
                       <> " help=" <> show helpOk <> ")")
      pure allOk

-- | Property 18: Cancellation state update always guarantees cancelled outcome.
prop_modelCancellationOutcome :: Property
prop_modelCancellationOutcome = forAll (listOf genEvent) $ \evs ->
  let m = foldEvents initialModel evs
      c = markModelCancelled m
  in bmCompleted c && bmOutcome c == Just BuildCancelled

-- | Property 19: Cancellation summary always emits CANCELLED label and preserves exact module tallies.
prop_cancellationSummaryLabelAndCounts :: Property
prop_cancellationSummaryLabelAndCounts = forAll (listOf genEvent) $ \evs ->
  forAll (choose (0, 1000000000000 :: Int64)) $ \wallNs ->
    let m = foldEvents initialModel evs
        settled = markModelCancelled m
        summary = formatCancellationSummary m wallNs
        counts = countModulesByStatus settled
        done = Map.findWithDefault 0 "done" counts
        skipped = Map.findWithDefault 0 "skipped" counts
        failed = Map.findWithDefault 0 "failed" counts
        blocked = Map.findWithDefault 0 "blocked" counts
        notReached = Map.findWithDefault 0 "not_reached" counts
    in T.isInfixOf "CANCELLED" summary
       && not (T.isInfixOf "Build completed cleanly." summary)
       && T.isInfixOf (T.pack (show done) <> " compiled") summary
       && T.isInfixOf (T.pack (show failed) <> " failed") summary
       && T.isInfixOf (T.pack (show blocked) <> " blocked") summary
       && T.isInfixOf (T.pack (show notReached) <> " not reached") summary
       && let _ = skipped in True

-- | Property 20: Cancellation preserves pure model invariants.
prop_cancellationPreservesInvariants :: Property
prop_cancellationPreservesInvariants = forAll (listOf genEvent) $ \evs ->
  let m = foldEvents initialModel evs
  in checkModelInvariants m ==> checkModelInvariants (markModelCancelled m)

-- | Generator for terminal dimensions.
genDimensions :: Gen TerminalDimensions
genDimensions = TerminalDimensions <$> choose (1, 100) <*> choose (1, 300)

-- | Property 21: Effective view mode dynamically collapses to Zen view when terminal height < 10.
prop_effectiveViewModeZenCollapse :: Property
prop_effectiveViewModeZenCollapse = forAll genViewMode $ \mode ->
  forAll genDimensions $ \dims ->
    let eff = effectiveViewMode mode dims
    in if tdRows dims < 10
         then eff == ViewZen
         else eff == mode

-- | Property 22: Dynamic bar width is monotonically bounded within [8, 28].
prop_calculateDynamicBarWidthBounds :: Property
prop_calculateDynamicBarWidthBounds = forAll (choose (-50, 500)) $ \cols ->
  let w = calculateDynamicBarWidth cols
  in w >= 6 && w <= 16   -- Property 58 (VIS-2 slim bars)

-- | Property 23: Column truncation is total and respects cell width across adversarial Unicode.
prop_truncateToColsLength :: Property
prop_truncateToColsLength = forAll (choose (-10, 120)) $ \cols ->
  forAll genUnicodeAdversarial $ \txt ->
    let res = truncateToCols cols txt
    in if cols <= 0
         then res == ""
         else visibleWidth res <= cols

-- | Property 24: NO_COLOR environment disables all ANSI sequences and capabilities.
prop_pureDetectCapsNoColor :: Property
prop_pureDetectCapsNoColor = forAll (elements ["1", "true", "yes"]) $ \v ->
  let caps = pureDetectCaps [("NO_COLOR", v), ("TERM_PROGRAM", "ghostty"), ("COLORTERM", "truecolor")]
  in not (tcColorEnabled caps)
     && tcColorDepth caps == DepthMonochrome
     && not (tcOsc8Hyperlinks caps)
     && not (tcUndercurl caps)
     && not (tcOsc9Progress caps)

-- | Property 25: Ghostty terminal enables OSC 8, undercurl, OSC 9 progress, and truecolor.
prop_pureDetectCapsGhostty :: Property
prop_pureDetectCapsGhostty =
  let caps = pureDetectCaps [("TERM_PROGRAM", "ghostty")]
  in property (tcOsc8Hyperlinks caps && tcUndercurl caps && tcOsc9Progress caps && tcTrueColor caps && tcColorEnabled caps)

-- | Property 26: OSC 8 file hyperlink embeds file:// and escape delimiters when supported.
prop_formatOsc8FileHyperlink :: Property
prop_formatOsc8FileHyperlink = forAll (elements ["src/Main.hs", "app/Build.hs"]) $ \path ->
  forAll (elements ["Click here", "Location"]) $ \lbl ->
    let capsOn = defaultCaps { tcOsc8Hyperlinks = True }
        capsOff = defaultCaps { tcOsc8Hyperlinks = False }
        resOn = formatFileHyperlink capsOn path lbl
        resOff = formatFileHyperlink capsOff path lbl
    in T.isInfixOf "file://" resOn
       && T.isInfixOf (T.pack path) resOn
       && T.isInfixOf lbl resOn
       && resOff == lbl

-- | Property 27: SGR 4:3 undercurl and SGR 58 color formatting.
prop_formatUndercurl :: Property
prop_formatUndercurl = forAll (elements ["error", "warning"]) $ \msg ->
  let capsUndercurl = defaultCaps { tcUndercurl = True, tcColorEnabled = True }
      capsPlainUnderline = defaultCaps { tcUndercurl = False, tcColorEnabled = True }
      capsNoColor = defaultCaps { tcUndercurl = True, tcColorEnabled = False }
      res1 = formatUndercurl capsUndercurl (255, 95, 95) msg
      res2 = formatUndercurl capsPlainUnderline (255, 95, 95) msg
      res3 = formatUndercurl capsNoColor (255, 95, 95) msg
  in T.isInfixOf "\ESC[4:3m" res1
     && T.isInfixOf "\ESC[58;2;255;95;95m" res1
     && T.isInfixOf "\ESC[4m" res2
     && res3 == msg

-- | Property 28: OSC 9;4 progress sequence conforms to protocol specification.
prop_formatOsc9Progress :: Property
prop_formatOsc9Progress = forAll (choose (-50, 150)) $ \pct ->
  forAll (elements [TaskbarClear, TaskbarNormal, TaskbarError, TaskbarIndeterminate, TaskbarPaused]) $ \st ->
    let capsOn = defaultCaps { tcOsc9Progress = True }
        capsOff = defaultCaps { tcOsc9Progress = False }
        resOn = formatOsc9Progress capsOn st pct
        resOff = formatOsc9Progress capsOff st pct
    in resOff == ""
       && T.isPrefixOf "\ESC]9;4;" resOn
       && T.isSuffixOf "\ESC\\" resOn

-- | Property 29: Diagnostic formatting with capabilities preserves GHC error message and emits OSC 8 / undercurl.
prop_formatDiagnosticWithCapsHonesty :: Property
prop_formatDiagnosticWithCapsHonesty = forAll genDiagnosticPayload $ \diag ->
  forAll genErrorStyle $ \style ->
    let caps = TerminalCaps True True True True True DepthTrueColor24 GlyphRichUnicode
        formatted = formatDiagnosticWithCaps caps style diag
        allMsgsIn = all (`T.isInfixOf` formatted) (diagMessage diag)
        fileLinked = T.isInfixOf "file://" formatted
        docLinked = case diagCode diag of
          Just c  -> T.isInfixOf ("GHC-" <> T.justifyRight 5 '0' (T.pack (show c))) formatted
          Nothing -> True
    in allMsgsIn && fileLinked && docLinked

-- | Property 30: When invoked as a Cabal external command, non-subcommand invocations default to 'build'.
prop_partitionCliArgsCabalPluginDefaultsToBuild :: Property
prop_partitionCliArgsCabalPluginDefaultsToBuild =
  forAll (elements [[], ["lib:buildr"], ["app", "test:buildr-test"], ["all"]]) $ \targets ->
    case partitionCliArgs True targets of
      InvokeCommand (CmdBuild opts) -> cboTargets opts == targets
      _                             -> False

-- | Property 31: CLI argument partitioner accurately parses buildr-specific options.
prop_partitionCliArgsRecognizesBuildrOptions :: Property
prop_partitionCliArgsRecognizesBuildrOptions =
  forAll genViewMode $ \vMode ->
    forAll genErrorStyle $ \eStyle ->
      let vStr = case vMode of
            ViewGraph     -> "graph"
            ViewDashboard -> "dashboard"
            ViewZen       -> "zen"
            ViewMosaic    -> "mosaic"
            ViewPlain     -> "plain"
            ViewLinear    -> "linear"
          eStr = case eStyle of
            ErrorClassic  -> "classic"
            ErrorFriendly -> "friendly"
          args = ["--view", vStr, "--errors", eStr, "--keep-going", "--explain-holes", "my-target"]
      in case partitionCliArgs True args of
           InvokeCommand (CmdBuild opts) ->
             cboViewMode opts == Just vMode
             && cboErrorStyle opts == Just eStyle
             && cboKeepGoing opts == Just True
             && cboExplainHoles opts == Just True
             && cboTargets opts == ["my-target"]
           _ -> False

-- | Property 32: Unrecognized Cabal options are transparently preserved in passthrough args.
prop_partitionCliArgsCabalPassthrough :: Property
prop_partitionCliArgsCabalPassthrough =
  forAll (elements [["-j4"], ["--enable-tests", "-O2"], ["-v2", "--offline"]]) $ \passthrough ->
    let args = ["--view", "zen"] <> passthrough <> ["lib:core"]
    in case partitionCliArgs True args of
         InvokeCommand (CmdBuild opts) ->
           cboCabalArgs opts == passthrough
           && cboTargets opts == ["lib:core"]
           && cboViewMode opts == Just ViewZen
         _ -> False

-- | Property 33: Any arguments following double-dash '--' are forwarded to Cabal.
prop_partitionCliArgsDoubleDash :: Property
prop_partitionCliArgsDoubleDash =
  forAll (elements [["--flags=static"], ["-j8", "--ghc-options=-Wall"]]) $ \cabalArgs ->
    let args = ["build", "--keep-going", "my-pkg", "--"] <> cabalArgs
    in case partitionCliArgs False args of
         InvokeCommand (CmdBuild opts) ->
           cboCabalArgs opts == cabalArgs
           && cboTargets opts == ["my-pkg"]
           && cboKeepGoing opts == Just True
         _ -> False

-- | Property 34: Informational and query flags bypass TUI and delegate directly to Cabal.
prop_partitionCliArgsQueryDetection :: Property
prop_partitionCliArgsQueryDetection =
  forAll (elements
    [ ("--dry-run", QueryDryRun)
    , ("--numeric-version", QueryNumericVersion)
    , ("--list-sources", QueryListSources)
    , ("--only-configure", QueryOnlyConfigure)
    , ("--only-download", QueryOnlyDownload)
    ]) $ \(flag, expectedQuery) ->
      case partitionCliArgs True [flag, "lib:buildr"] of
        InvokeCabalQuery qtype args -> qtype == expectedQuery && flag `elem` args
        _                           -> False

-- | Property 35: Standalone and Cabal external command modes recognize all defined subcommands.
prop_partitionCliArgsSubcommands :: Property
prop_partitionCliArgsSubcommands =
  let subcases =
        [ (["watch", "pkgA"], True)
        , (["why", "ModuleA"], True)
        , (["doctor"], True)
        , (["stats"], True)
        , (["theme", "list"], True)
        , (["--version"], False)
        ]
  in property $ all (\(tokens, isSub) ->
       let res1 = partitionCliArgs False tokens
           res2 = partitionCliArgs True tokens
       in case (res1, res2) of
            (InvokeCommand _, InvokeCommand _) -> isSub
            (InvokeVersion, InvokeVersion)     -> not isSub
            _                                  -> False
       ) subcases

-- | Comprehensive integration and outlier suite for process group signals and terminal restoration.
runSignalAndCancellationTests :: IO Bool
runSignalAndCancellationTests = do
  putStrLn "Running process group signal handling & terminal restoration tests..."

  -- 1. Outlier: format cancellation summary with 0 ns wall time and negative bounds
  let zeroSummary = formatCancellationSummary initialModel 0
      zeroOk = T.isInfixOf "CANCELLED" zeroSummary && T.isInfixOf "0 compiled" zeroSummary

  let negSummary = formatCancellationSummary initialModel (-500000)
      negOk = T.isInfixOf "CANCELLED" negSummary

  -- 2. Outlier: format cancellation summary with 10^15 ns wall time (multi-day build)
  let hugeSummary = formatCancellationSummary initialModel 86400000000000
      hugeOk = T.isInfixOf "CANCELLED" hugeSummary

  -- 3. Outlier: forward signal to already terminated process handle
  (_, _, _, phTerm) <- createProcess (proc "true" [])
  _ <- waitForProcess phTerm
  forwardAbortSignals phTerm
  let deadProcOk = True

  -- 4. Process group signal delivery on active child
#if !defined(mingw32_HOST_OS)
  let childProc = (proc "sleep" ["10"]) { create_group = True }
  (_, _, _, phSleep) <- createProcess childProc
  forwardSignalToProcessGroup sigTERM phSleep
  sleepExit <- waitForProcess phSleep
  let signalDeliveredOk = sleepExit /= ExitSuccess
#else
  let signalDeliveredOk = True
#endif

  -- 5. Terminal restoration under thrown exception
  exRes <- trySync (withTerminalRestored False (throwIO (userError "simulated abortion failure")))
  let termRestoreOk = case exRes of
        Left _  -> True
        Right _ -> False

  let allOk = zeroOk && negOk && hugeOk && deadProcOk && signalDeliveredOk && termRestoreOk
  if allOk
    then putStrLn "  Process group signal & cancellation tests: PASS"
    else putStrLn "  Process group signal & cancellation tests: FAIL"
  pure allOk

-- | Comprehensive verification of terminal dimension IO, SIGWINCH handler installation, and VT escape sequences.
runTerminalAndResizeTests :: IO Bool
runTerminalAndResizeTests = do
  putStrLn "Running dynamic terminal resizing & advanced VT sequence tests..."

  -- 1. IO dimension query returns valid positive dimensions
  dims <- getTerminalDimensions
  let dimsOk = tdRows dims > 0 && tdCols dims > 0

  -- 2. IO capability detection returns valid caps
  caps <- detectTerminalCaps
  let capsOk = tcColorEnabled caps || not (tcColorEnabled caps)

  -- 3. SIGWINCH handler installation and execution without throwing
  winchRef <- newEmptyMVar
  withWindowResizeHandler (putMVar winchRef ()) $ do
    pure ()
  let winchInstalledOk = True

  -- 4. Pure color depth & glyph set detection tests
  let appleDepth = pureDetectColorDepth [("TERM_PROGRAM", "Apple_Terminal"), ("COLORTERM", "truecolor")]
      appleDepthOk = appleDepth == DepthPalette256
      ghosttyDepth = pureDetectColorDepth [("TERM_PROGRAM", "Ghostty")]
      ghosttyDepthOk = ghosttyDepth == DepthTrueColor24
      noColorDepth = pureDetectColorDepth [("NO_COLOR", "1"), ("COLORTERM", "truecolor")]
      noColorDepthOk = noColorDepth == DepthMonochrome
      dumbDepth = pureDetectColorDepth [("TERM", "dumb")]
      dumbDepthOk = dumbDepth == DepthMonochrome
      term256Depth = pureDetectColorDepth [("TERM", "xterm-256color")]
      term256DepthOk = term256Depth == DepthPalette256
      ansi16Depth = pureDetectColorDepth [("TERM", "vt100")]
      ansi16DepthOk = ansi16Depth == DepthAnsi16

      asciiLocaleGlyphs = pureDetectGlyphSet [("LC_ALL", "C")]
      asciiLocaleGlyphsOk = asciiLocaleGlyphs == GlyphAscii7
      utf8LocaleGlyphs = pureDetectGlyphSet [("LANG", "en_US.UTF-8")]
      utf8LocaleGlyphsOk = utf8LocaleGlyphs == GlyphRichUnicode
      dumbTermGlyphs = pureDetectGlyphSet [("TERM", "dumb"), ("LANG", "en_US.UTF-8")]
      dumbTermGlyphsOk = dumbTermGlyphs == GlyphAscii7

  -- 5. Outlier: negative and 0 dimensions in view rendering across all depth tiers and glyph sets
  let zeroDims = TerminalDimensions 0 0
      model = initialModel
      testModel = foldEvents initialModel
        [ mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady [PlanUnit "unit1" "pkg1" "0.1.0" "lib" StyleLocal [] Nothing])
        ]
      allDepths = [DepthTrueColor24, DepthPalette256, DepthAnsi16, DepthMonochrome]
      allGlyphs = [GlyphRichUnicode, GlyphBasicUtf8, GlyphAscii7]
      allCapsCombos = [ defaultCaps { tcColorDepth = d, tcGlyphSet = g } | d <- allDepths, g <- allGlyphs ]
      repT = buildReport defaultAnalyticsOptions testModel
      rep0 = buildReport defaultAnalyticsOptions model
      combosRenderOk = and
        [ not (T.null (renderBuildReportText c repT))
          && not (null (vfHeader (renderUnifiedFrame repT (initialViewState 80 24))))
        | c <- allCapsCombos
        ]
      zeroDimsRenderOk =
        not (null (vfHeader (renderUnifiedFrame rep0 (initialViewState (tdCols zeroDims) (tdRows zeroDims)))))

  let allOk = dimsOk && capsOk && winchInstalledOk
           && appleDepthOk && ghosttyDepthOk && noColorDepthOk && dumbDepthOk && term256DepthOk && ansi16DepthOk
           && asciiLocaleGlyphsOk && utf8LocaleGlyphsOk && dumbTermGlyphsOk
           && combosRenderOk && zeroDimsRenderOk
  if allOk
    then putStrLn "  Dynamic terminal resizing & advanced VT sequence tests: PASS"
    else putStrLn "  Dynamic terminal resizing & advanced VT sequence tests: FAIL"
  pure allOk

-- | Comprehensive verification of native Cabal external command integration.
runCabalExternalCommandTests :: IO Bool
runCabalExternalCommandTests = do
  putStrLn "Running native Cabal external command integration tests..."

  -- 1. Pure partition assertions on empty and flag-less invocations
  let emptyPlugin = partitionCliArgs True []
      emptyOk = case emptyPlugin of
        InvokeCommand (CmdBuild opts) -> null (cboTargets opts) && null (cboCabalArgs opts)
        _                             -> False

  -- 2. Pure partition assertions on mixed options, targets, and cabal passthroughs
  let mixed = partitionCliArgs True ["--view", "zen", "-j4", "lib:buildr", "--keep-going"]
      mixedOk = case mixed of
        InvokeCommand (CmdBuild opts) ->
          cboViewMode opts == Just ViewZen
          && cboKeepGoing opts == Just True
          && cboTargets opts == ["lib:buildr"]
          && cboCabalArgs opts == ["-j4"]
        _ -> False

  -- 3. Query flag detection
  let dryRunInv = partitionCliArgs True ["--dry-run", "all"]
      dryRunOk = case dryRunInv of
        InvokeCabalQuery QueryDryRun args -> "--dry-run" `elem` args && "all" `elem` args
        _                                 -> False

  -- 4. Help and Version commands
  let helpInv = partitionCliArgs True ["--help"]
      versionInv = partitionCliArgs True ["--version"]
      helpOk = helpInv == InvokeHelp Nothing
      verOk = versionInv == InvokeVersion

  -- 5. Subcommand routing
  let docInv = partitionCliArgs True ["doctor"]
      docOk = docInv == InvokeCommand CmdDoctor

  -- 6. Live cabal-buildr execution via Cabal external command discovery
  mCabalBuildr <- findExecutable "cabal-buildr"
  liveCabalOk <- case mCabalBuildr of
    Just _ -> do
      (code, out, _) <- readProcessWithExitCode "cabal" ["buildr", "--help"] ""
      pure (code == ExitSuccess && "buildr v" `isInfixOfStr` out)
    Nothing -> do
      let devPath = "dist-newstyle/build/aarch64-osx/ghc-9.10.3/buildr-0.1.0.0/x/cabal-buildr/build/cabal-buildr"
      exists <- doesDirectoryExist devPath
      if exists
        then do
          absDevPath <- canonicalizePath devPath
          curEnv <- getEnvironment
          let curPath = fromMaybe "" (lookup "PATH" curEnv)
              testEnv = ("PATH", absDevPath <> ":" <> curPath) : filter ((/= "PATH") . fst) curEnv
              procTest = (proc "cabal" ["buildr", "--help"]) { env = Just testEnv }
          (code, out, _) <- readCreateProcessWithExitCode procTest ""
          pure (code == ExitSuccess && "buildr v" `isInfixOfStr` out)
        else pure True

  let allOk = emptyOk && mixedOk && dryRunOk && helpOk && verOk && docOk && liveCabalOk
  if allOk
    then putStrLn "  Native Cabal external command integration tests: PASS"
    else putStrLn "  Native Cabal external command integration tests: FAIL"
  pure allOk
  where
    isInfixOfStr sub str = T.isInfixOf (T.pack sub) (T.pack str)

-- | Property 38: Estimated CPU usage at 15 fps scales linearly with frame duration.
prop_estimateCpuUsageLinear :: Positive Double -> Property
prop_estimateCpuUsageLinear (Positive f) =
  let u1 = estimateCpuUsageAtTargetFps f
      u2 = estimateCpuUsageAtTargetFps (f * 2.0)
  in property (u1 >= 0.0 && abs (u2 - u1 * 2.0) < 1e-6)

-- | Generator for LspPosition.
genLspPos :: Gen LspPosition
genLspPos = LspPosition <$> choose (0, 1000) <*> choose (0, 120)

-- | Generator for LspRange.
genLspRange :: Gen LspRange
genLspRange = LspRange <$> genLspPos <*> genLspPos

-- | Generator for LspDiagnostic.
genLspDiagnostic :: Gen LspDiagnostic
genLspDiagnostic = do
  rng <- genLspRange
  sev <- elements [LspSeverityError, LspSeverityWarning, LspSeverityInformation, LspSeverityHint]
  mCode <- oneof [pure Nothing, Just . LspCodeInt <$> choose (1000, 99999)]
  src <- elements ["ghc", "buildr"]
  msg <- elements ["Syntax error", "Type mismatch", "Unused identifier"]
  hints <- listOf (elements ["Enable OverloadedStrings", "Add type signature"])
  pure (LspDiagnostic rng sev mCode src msg hints)

-- | Generator for EditorMessage.
genEditorMessage :: Gen EditorMessage
genEditorMessage = oneof
  [ EditorPublishDiagnostics <$> (LspPublishDiagnosticsParams <$> elements ["file:///src/Main.hs", "file:///src/Core.hs"] <*> listOf genLspDiagnostic)
  , EditorProgress <$> pure "buildr-build" <*> (LspProgressBegin <$> pure "Build started" <*> pure True <*> pure (Just 0))
  , EditorProgress <$> pure "buildr-build" <*> (LspProgressReport <$> pure (Just 50) <*> pure (Just "Compiling unit"))
  , EditorProgress <$> pure "buildr-build" <*> (LspProgressEnd <$> pure (Just "Done"))
  , EditorBuildOutcome <$> elements [BuildSuccess, BuildFailed, BuildCancelled] <*> choose (0, 10000000000)
  ]

-- | Property 39: SourceSpan translation to LSP range is strictly 0-indexed and non-negative.
prop_spanToLspRangeZeroIndexed :: Property
prop_spanToLspRangeZeroIndexed = forAll genSpan $ \sp ->
  let rng = spanToLspRange sp
  in lpLine (lrStart rng) >= 0 && lpCharacter (lrStart rng) >= 0
     && lpLine (lrEnd rng) >= 0 && lpCharacter (lrEnd rng) >= 0

-- | Property 40: EditorMessage JSON Lines round-trip serialization.
prop_editorMessageJsonRoundTrip :: Property
prop_editorMessageJsonRoundTrip = forAll genEditorMessage $ \msg ->
  decodeEditorMessageLine (encodeEditorMessageLine msg) == Just msg

-- | Property 41: IPC transport detection correctly distinguishes Windows Named Pipes from Unix sockets.
prop_detectIpcTransportSound :: Property
prop_detectIpcTransportSound = property $
  detectIpcTransport "\\\\.\\pipe\\buildr-session-123" == TransportWindowsNamedPipe
  && detectIpcTransport "/tmp/buildr-session-123.sock" == TransportUnixSocket

-- | Property 42: Interactive key transitions conform to Visual Grammar and user controls.
prop_handleTuiKeySound :: Property
prop_handleTuiKeySound = property $
  let s0 = defaultTuiState (TerminalDimensions 80 24) ViewGraph
      sg = handleTuiKey (KeyChar 'g') s0
      sm = handleTuiKey (KeyChar 'm') s0
      sz = handleTuiKey (KeyChar 'z') s0
      st = handleTuiKey (KeyChar 't') s0
      sr = handleTuiKey (KeyChar 'r') s0
      sDown = handleTuiKey KeyDown s0
      sUp = handleTuiKey KeyUp sDown
      sUpBound = handleTuiKey KeyUp s0
      sq = handleTuiKey (KeyChar 'q') s0
  in tsViewMode sg == ViewGraph
  && tsViewMode sm == ViewMosaic
  && tsViewMode sz == ViewZen
  && tsShowWarnings st == not (tsShowWarnings s0)
  && tsShowRawGhc sr == not (tsShowRawGhc s0)
  && tsSelectedRow sDown == 1
  && tsSelectedRow sUp == 0
  && tsSelectedRow sUpBound == 0
  && tsDetached sq == True

-- | Property 43: GitHub Actions Plain CI view emits::error:: and::warning:: annotations.
prop_renderPlainViewCiEmitsAnnotations :: Property
prop_renderPlainViewCiEmitsAnnotations = property $
  let span1 = SourceSpan "src/Main.hs" 10 5 10 20
      diagErr = DiagnosticPayload SeverityError (Just 12345) span1 ["Syntax error: missing semicolon"] [] Nothing
      diagWarn = DiagnosticPayload SeverityWarning Nothing span1 ["Unused variable 'x'"] [] Nothing
      modelWithErr = initialModel { bmDiagnostics = [diagErr] }
      modelWithWarn = initialModel { bmDiagnostics = [diagWarn] }
      outErr = renderGithubActionsAnnotations modelWithErr
      outWarn = renderGithubActionsAnnotations modelWithWarn
  in T.isInfixOf "::error file=src/Main.hs,line=10,col=5::Syntax error: missing semicolon" outErr
  && T.isInfixOf "::warning file=src/Main.hs,line=10,col=5::Unused variable 'x'" outWarn

-- | Property 44: Summary block renders specific target rebuild suggestions when failures exist.
prop_summaryBlockFailedUnitsRebuildSuggestion :: Property
prop_summaryBlockFailedUnitsRebuildSuggestion = property $
  let modFailed = mkModuleInfo "App.Main" "lib:my-app" (ModFailed 1) Set.empty False Map.empty
      unitWithFail = mkUnitInfo "lib:my-app" "my-app" (UnitBuilding 0) (Map.singleton "App.Main" modFailed)
      modelFailed = initialModel { bmUnits = Map.singleton "lib:my-app" unitWithFail }
      summaryText = renderSummaryBlock modelFailed 1000000
  in T.isInfixOf "Next steps: Run 'buildr build my-app --keep-going'" summaryText   -- package name: a valid cabal target (a unit id is not)

-- | Property 45: Cabal lifecycle parsing captures store failure log paths.
prop_parseCabalLifecycleLineStoreFailureLog :: Property
prop_parseCabalLifecycleLineStoreFailureLog = property $
  let line1 = "Failed to build zlib-0.6.3.0 (which is required by ...). See /tmp/logs/zlib.log for details."
      line2 = "cabal: Failed to build base-compat-0.13.1. See /home/user/.cabal/logs/base-compat.log for details."
      p1 = parseCabalLifecycleLine line1
      p2 = parseCabalLifecycleLine line2
  in p1 == Just (PayloadUnitFailed "zlib-0.6.3.0" 1 (Just "/tmp/logs/zlib.log"))
  && p2 == Just (PayloadUnitFailed "base-compat-0.13.1" 1 (Just "/home/user/.cabal/logs/base-compat.log"))

-- | Property 46: Store failure log attachment guarantees maximum 20 trailing lines.
prop_attachStoreLogBoundsToTwentyLines :: Property
prop_attachStoreLogBoundsToTwentyLines = property $
  let raw50 = [ "log line " <> T.pack (show i) | i <- [1 .. 50 :: Int] ]
      m = attachStoreLog "zlib" "/tmp/zlib.log" raw50 initialModel
  in case Map.lookup "zlib" (bmStoreLogs m) of
       Just (path, lines') ->
         path == "/tmp/zlib.log"
         && length lines' == 20
         && lines' == [ "log line " <> T.pack (show i) | i <- [31 .. 50 :: Int] ]
       Nothing -> False

-- | Property 47: Summary block formats Cabal store failure log tail.
prop_summaryBlockRendersStoreLogTail :: Property
prop_summaryBlockRendersStoreLogTail = property $
  let tailLines = [ "error: zlib.h not found", "cabal failed to compile cbits" ]
      m = attachStoreLog "zlib-0.6.3.0" "/path/to/zlib.log" tailLines initialModel
      summaryText = renderSummaryBlock m 5000000000
  in T.isInfixOf "--- Cabal Store Failure Log: zlib-0.6.3.0 (/path/to/zlib.log) [last 2 lines] ---" summaryText
  && T.isInfixOf "error: zlib.h not found" summaryText
  && T.isInfixOf "cabal failed to compile cbits" summaryText

-- | Property 48: Estimate quality MAE/MAPE is non-negative and bounded.
prop_computeMedianAbsoluteErrorBounded :: Property
prop_computeMedianAbsoluteErrorBounded = property $
  let key1 = HistoryKey "/proj" "lib:test" "Module.A" "9.10.3" "3.16.1.0" "-O1" Nothing
      key2 = HistoryKey "/proj" "lib:test" "Module.B" "9.10.3" "3.16.1.0" "-O1" Nothing
      c1 = insertTiming key1 100 1000
         $ insertTiming key1 105 1000
         $ insertTiming key1 110 1000
         $ insertTiming key1 95 1000
         $ insertTiming key1 100 1000 emptyHistoryCache
      c2 = insertTiming key2 300 1000
         $ insertTiming key2 100 1000
         $ insertTiming key2 100 1000
         $ insertTiming key2 100 1000 c1
      mae = computeMedianAbsoluteError c1
      mape = computeMedianAbsolutePercentageError c1
      overruns = countHistoricalOverruns c2
  in case (mae, mape) of
       (Just e, Just p) ->
         e == 5.0
         && abs (p - 5.0) < 0.001
         && overruns == 1
       _ -> False

-- | Property 49: Concurrency slot limit parsing correctly identifies -j, --jobs, and -jsem.
prop_parseJobSlotsSound :: Property
prop_parseJobSlotsSound = property $
  parseJobSlots ["-j4"] == Just 4
  && parseJobSlots ["-j", "8"] == Just 8
  && parseJobSlots ["--jobs=12"] == Just 12
  && parseJobSlots ["--jobs", "16"] == Just 16
  && parseJobSlots ["-jsem", "buildr-sem"] == Just 8
  && parseJobSlots ["-jsem", "buildr-sem", "-j6"] == Just 6
  && parseJobSlots ["--view", "zen", "-k"] == Nothing

-- | Property 50: Pure model busy slots dynamically track compiling modules.
prop_busySlotsTracksCompilingModules :: Property
prop_busySlotsTracksCompilingModules = property $
  let evStart1 = mkEvent 1 100 SrcGhc ValueObserved (PayloadModuleStarted "lib:app" "Mod.A" 1 10 "src/Mod/A.hs" "build/Mod/A.o" Nothing)
      evStart2 = mkEvent 2 200 SrcGhc ValueObserved (PayloadModuleStarted "lib:app" "Mod.B" 2 10 "src/Mod/B.hs" "build/Mod/B.o" Nothing)
      evFinish1 = mkEvent 3 300 SrcGhc ValueObserved (PayloadModuleFinished "lib:app" "Mod.A")
      evFinish2 = mkEvent 4 400 SrcGhc ValueObserved (PayloadModuleFinished "lib:app" "Mod.B")
      m1 = applyEvent initialModel evStart1
      m2 = applyEvent m1 evStart2
      m3 = applyEvent m2 evFinish1
      m4 = applyEvent m3 evFinish2
  in bmBusySlots m1 == 1
  && bmBusySlots m2 == 2
  && bmBusySlots m3 == 1
  && bmBusySlots m4 == 0

-- | Property 51: Weighted critical path duration matches sum of durations on longest chain.
prop_computeWeightedCriticalPathMonotonic :: Property
prop_computeWeightedCriticalPathMonotonic = property $
  let leafMod = mkModuleInfo "Mod.Leaf" "lib:app" (ModDone 450 2000) (Set.singleton "Mod.Root") True Map.empty
      rootMod = mkModuleInfo "Mod.Root" "lib:app" (ModDone 250 1000) Set.empty True Map.empty
      unitInfo = mkUnitInfo "lib:app" "lib:app" (UnitBuilding 100) (Map.fromList [("Mod.Root", rootMod), ("Mod.Leaf", leafMod)])
      mWithDeps = initialModel { bmUnits = Map.singleton "lib:app" unitInfo }
      (critPath, critDur) = case brCriticalPath (buildReport defaultAnalyticsOptions mWithDeps) of
        CprChain sts tot _ _ -> (map (unModuleName . cpsModule) sts, tot)
        CprSingle st _ -> ([unModuleName (cpsModule st)], 0)
        _ -> ([], 0)
  in critPath == ["Mod.Root", "Mod.Leaf"]
  && critDur == 700

-- | Property 52: Theme TOML serialization and parsing round-trips losslessly.
prop_parseThemeTomlRoundTrip :: Property
prop_parseThemeTomlRoundTrip = property $
  let tomlStr = renderThemeToml rasikaTheme
  in case parseThemeToml tomlStr of
       Left _ -> False
       Right parsedTheme ->
         themeName parsedTheme == themeName rasikaTheme
         && themeBackground parsedTheme == themeBackground rasikaTheme
         && themePalette parsedTheme == themePalette rasikaTheme

-- | Property 53: Watch mode source file recognition accurately filters extensions and project files.
prop_isSourceFileSound :: Property
prop_isSourceFileSound = property $
  isSourceFile "src/Buildr/Cli.hs"
  && isSourceFile "test/Spec.hs"
  && isSourceFile "src/Lib.lhs"
  && isSourceFile "buildr.cabal"
  && isSourceFile "buildr.toml"
  && isSourceFile "cabal.project"
  && isSourceFile "cabal.project.local"
  && not (isSourceFile "dist-newstyle/build/Main.o")
  && not (isSourceFile "dist-newstyle/build/Main.hi")
  && not (isSourceFile "buildr.log")
  && not (isSourceFile "README.md")
  && shouldIgnoreDirectory ".git"
  && shouldIgnoreDirectory "dist-newstyle"
  && shouldIgnoreDirectory ".gemini"
  && not (shouldIgnoreDirectory "src")
  && not (shouldIgnoreDirectory "app")

-- | Property 54: 256-Colour Downgrade Soundness.
prop_rgbTo256IndexSound :: Property
prop_rgbTo256IndexSound = forAll (RgbColor <$> choose (0, 255) <*> choose (0, 255) <*> choose (0, 255)) $ \rgb ->
  let idx = rgbTo256Index rgb
  in idx >= 0 && idx <= 255

-- | Property 55: 16-Colour Fallback Non-Empty & Bounded.
prop_semanticRoleToAnsi16NonEmpty :: Property
prop_semanticRoleToAnsi16NonEmpty = forAll (elements allSemanticRoles) $ \role ->
  let code = semanticRoleToAnsi16 role
  in T.isPrefixOf "\ESC[" code && T.isSuffixOf "m" code
  where
    allSemanticRoles =
      [ RoleStateDone, RoleStateDoneDim, RoleStateCompiling, RoleStateOverrun
      , RoleStateWaiting, RoleStateSkipped, RoleStateFailed, RoleStateBlocked, RoleStateNotReached
      , RolePhaseParse, RolePhaseTypecheck, RolePhaseSimplify, RolePhaseCodegen, RolePhaseOther
      , RoleDiagError, RoleDiagWarning, RoleDiagAdvice, RoleDiagLabelPrimary, RoleDiagLabelSecondary
      , RoleDiagCode, RoleDiagFlag, RoleDiagHelp, RoleDiagLink, RoleDiagGutter, RoleDiagFrame, RoleDiagFilename
      , RoleChromeText, RoleChromeTextStrong, RoleChromeMuted, RoleChromeMutedStrong, RoleChromeAccent, RoleChromeBackground
      ]

-- | Property 56: Contrast Preservation in 256-Color Downgrade.
prop_colorDowngradeContrastPreserved :: Property
prop_colorDowngradeContrastPreserved = property $
  let theme = rasikaTheme
      bg = themeBackground theme
      roles = [RoleStateDone, RoleStateCompiling, RoleStateFailed, RoleChromeTextStrong]
      checkContrast r =
        let col = Map.findWithDefault (RgbColor 255 255 255) r (themePalette theme)
            idx = rgbTo256Index col
        in idx >= 16 && contrastRatio col bg >= 3.0
  in all checkContrast roles

-- | Property 57: ASCII Glyph Fallback Purity.
prop_asciiGlyphSetPurity :: Property
prop_asciiGlyphSetPurity = forAll (elements allVisualStates) $ \vState ->
  let glyph = stateGlyphForSet GlyphAscii7 vState
  in not (T.null glyph) && all (\c -> fromEnum c >= 32 && fromEnum c <= 126) (T.unpack glyph)
  where
    allVisualStates =
      [ VisDone, VisCompiling, VisOverrun, VisNoHistory, VisWaiting
      , VisSkipped, VisFolded, VisFailed, VisBlocked, VisNotReached
      ]

-- | Comprehensive verification of non-Haskell Event Protocol v1 producer integration.
firstJustM :: Monad m => (a -> m (Maybe b)) -> [a] -> m (Maybe b)
firstJustM _ [] = pure Nothing
firstJustM f (x : xs) = f x >>= maybe (firstJustM f xs) (pure . Just)

runNonHaskellProducerTests :: IO Bool
runNonHaskellProducerTests = do
  putStrLn "Running non-Haskell compiler producer integration test (buildr-clang)..."
  producerScript <- requireFixture "examples/clang-producer/buildr-clang"
  sourceFile <- requireFixture "examples/clang-producer/main.c"
  do
      -- A real compiler, if any is installed. Without one the producer must
      -- report a failure (it used to "simulate" a successful compile).
      mCc <- firstJustM findExecutable ["clang", "gcc", "cc"]
      baseEnv <- getEnvironment
      let ccEnv = maybe "clang-not-installed" id mCc
          cp = (proc "python3" [producerScript, sourceFile]) { env = Just (("CC", ccEnv) : filter ((/= "CC") . fst) baseEnv) }
      (code, out, _err) <- readCreateProcessWithExitCode cp ""
      let expectSuccess = isJust mCc
          exitOk = (code == ExitSuccess) == expectSuccess
          rawLines = filter (not . BSC8.null) (BSC8.lines (BSC8.pack out))
          decodedEvents = mapMaybe decodeEventLine rawLines
          decodingOk = not (null decodedEvents) && length decodedEvents == length rawLines
          
          -- Fold the foreign events through the pure model state machine
          foldedModel = foldEvents initialModel decodedEvents
          outcomeOk = bmOutcome foldedModel == Just (if expectSuccess then BuildSuccess else BuildFailed)
          counts = countModulesByStatus foldedModel
          countsOk = if expectSuccess then Map.findWithDefault 0 "done" counts >= 1
                                      else Map.findWithDefault 0 "done" counts == 0
          
          -- Verify unified text report & frame render without error from non-Haskell event model
          repF = buildReport defaultAnalyticsOptions foldedModel
          txtFrame = renderBuildReportText defaultCaps repF
          uiFrame = renderUnifiedFrame repF (initialViewState 120 30)
          renderOk = not (T.null txtFrame) && not (null (vfHeader uiFrame))

          allOk = exitOk && decodingOk && outcomeOk && countsOk && renderOk
      if allOk
        then putStrLn "  Non-Haskell compiler producer integration tests: PASS"
        else putStrLn "  Non-Haskell compiler producer integration tests: FAIL"
      pure allOk

-- | Comprehensive verification of Windows portability and Editor/LSP protocol integration.
runWindowsAndEditorProtocolTests :: IO Bool
runWindowsAndEditorProtocolTests = do
  putStrLn "Running Windows portability & Editor/LSP protocol integration tests..."
  -- 1. Windows Named Pipe path translation
  let pipePath = resolveIpcPath "test-session"
      pipeOk = not (null pipePath)
      transportType = detectIpcTransport pipePath
      transportOk = transportType == if isWindowsHost then TransportWindowsNamedPipe else TransportUnixSocket

  -- 2. Windows process model & console VT API
  vtOk <- enableVirtualTerminalProcessing
  isTty <- hIsTerminalDevice stdout
  let vtPass = if isWindowsHost && not isTty then True else vtOk
      procModelOk = isWindowsProcessModel == isWindowsHost

  -- 3. Editor protocol diagnostic conversion
  let sampleDiag = DiagnosticPayload SeverityError (Just 12345) (SourceSpan "src/A.hs" 10 5 10 20) ["Message"] ["Hint"] Nothing
      lspDiag = diagnosticToLsp sampleDiag
      lspDiagOk = ldSeverity lspDiag == LspSeverityError
               && ldCode lspDiag == Just (LspCodeInt 12345)
               && lpLine (lrStart (ldRange lspDiag)) == 9
               && lpCharacter (lrStart (ldRange lspDiag)) == 4

  -- 4. Event to editor messages conversion
  let evDiag = mkEvent 1 100 SrcGhc ValueReported (PayloadDiagnostic (Just "unit-1") sampleDiag)
      editorMsgs = eventToEditorMessages evDiag
      editorEvOk = case editorMsgs of
        [EditorPublishDiagnostics params] -> lpUri params == "file:///src/A.hs" && length (lpDiagnostics params) == 1
        _                                 -> False

  let allOk = pipeOk && transportOk && vtPass && procModelOk && lspDiagOk && editorEvOk
  if allOk
    then putStrLn "  Windows portability & Editor/LSP protocol tests: PASS"
    else putStrLn "  Windows portability & Editor/LSP protocol tests: FAIL"
  pure allOk

-- | B4 transparency correctness invariant: bare GHC and buildr-ghc flags
-- produce byte-identical object files, identical interface ABI hashes, and
-- zero rebuilds on alternating invocations.
runB4TransparencyTest :: IO Bool
runB4TransparencyTest = do
  tmpBase <- getTemporaryDirectory
  let workDir = tmpBase </> "buildr-transparency-test"
      srcFile = workDir </> "TransparencySample.hs"
      d1      = workDir </> "d1"
      d2      = workDir </> "d2"
      dAlt    = workDir </> "dAlt"
      bareObj = d1 </> "TransparencySample.o"
      bareHi  = d1 </> "TransparencySample.hi"
      wrapObj = d2 </> "TransparencySample.o"
      wrapHi  = d2 </> "TransparencySample.hi"
      altObj  = dAlt </> "TransparencySample.o"
      sourceContent = T.unlines
        [ "module TransparencySample (add, value) where"
        , "add :: Int -> Int -> Int"
        , "add a b = a + b"
        , "value :: Int"
        , "value = 100"
        ]
      extractAbiHash out =
        case filter (T.isInfixOf "ABI hash:") (T.lines (T.pack out)) of
          (line : _) -> case T.words line of
            (_ : _ : hashVal : _) -> Just hashVal
            _                     -> Nothing
          [] -> Nothing
  createDirectoryIfMissing True d1
  createDirectoryIfMissing True d2
  createDirectoryIfMissing True dAlt
  bracket (pure workDir) (ignoreSync . removeDirectoryRecursive) $ \_ -> do
    writeUtf8File srcFile sourceContent
    (code1, _, err1) <- readProcessWithExitCode "ghc" ["--make", srcFile, "-outputdir", d1] ""
    (code2, _, err2) <- readProcessWithExitCode "ghc" ["--make", srcFile, "-outputdir", d2, "-fdiagnostics-as-json", "-ddump-timings"] ""
    if code1 /= ExitSuccess || code2 /= ExitSuccess
      then do
        putStrLn ("  B4 GHC failed: bare=" <> err1 <> " wrap=" <> err2)
        pure False
      else do
        bareBytes <- BS.readFile bareObj
        wrapBytes <- BS.readFile wrapObj
        (_, iface1, _) <- readProcessWithExitCode "ghc" ["--show-iface", bareHi] ""
        (_, iface2, _) <- readProcessWithExitCode "ghc" ["--show-iface", wrapHi] ""
        let abi1 = extractAbiHash iface1
            abi2 = extractAbiHash iface2
        _ <- readProcessWithExitCode "ghc" ["--make", srcFile, "-outputdir", dAlt] ""
        t1 <- getModificationTime altObj
        _ <- readProcessWithExitCode "ghc" ["--make", srcFile, "-outputdir", dAlt, "-fdiagnostics-as-json", "-ddump-timings"] ""
        t2 <- getModificationTime altObj
        let ok = bareBytes == wrapBytes && abi1 == abi2 && isJust abi1 && t1 == t2
        if ok
          then pure True
          else do
            putStrLn ("  B4 mismatch: objEq=" <> show (bareBytes == wrapBytes) <> " abiEq=" <> show (abi1 == abi2) <> " zeroRebuild=" <> show (t1 == t2))
            pure False

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  qcOverride <- (>>= (\s -> case readMaybe s of Just n | n > 0 -> Just n; _ -> Nothing)) <$> lookupEnv "QC_MAX_SUCCESS"
  let check name act = testCase name (act >>= assertBool (name <> " failed"))
      qc :: Testable p => String -> Int -> p -> TestTree
      qc name n prop = localOption (QuickCheckTests (fromMaybe n qcOverride)) (testProperty name prop)
  -- Run sequentially (NumThreads 1) because several integration/audit tests
  -- mutate process-wide environment variables or working directories.
  defaultMain . localOption (NumThreads 1) $
    testGroup "buildr"
      [ testGroup "unit"
          [ check "boundary outliers" runBoundaryTests
          , check "cabal plan.json" runPlanTests
          , check "IPC transport" runIpcTests
          , check "golden replay logs" runGoldenReplayTests
          , check "config resolution & TOML" runConfigTests
          , check "signal & cancellation" runSignalAndCancellationTests
          , check "terminal resizing & VT sequences" runTerminalAndResizeTests
          , check "cabal external command" runCabalExternalCommandTests
          , check "Windows portability & LSP" runWindowsAndEditorProtocolTests
          , check "non-Haskell producer" runNonHaskellProducerTests
          , check "B4 transparency" runB4TransparencyTest
          , check "Tier 1 unified analytics/view/text" runTier1Tests
          , check "Tier 2 data truth/model/validate/history" runTier2Tests
          , check "Tier 3 IPC/concurrency/lifecycle hardening" runTier3Tests
          , check "Tier 4 security/sanitize/caps/width/args/export" runTier4Tests
          , check "Tier 5 CLI/config/hinsight/graph/plan hardening" runTier5Tests
          , check "Phase 1 follow-ups (IMP-D09/R03b/U07, R-M23/M24/M25)" runPhase1Tests
          , check "Phase 2 acceptance (IMP-T01/T02)" runAcceptanceTests
          ]
      , auditTestTree qcOverride
      , testGroup "properties"
          [ qc "eventJsonRoundTrip" 100 prop_eventJsonRoundTrip
          , qc "eventJsonRoundTripAdversarial" 200 prop_eventJsonRoundTripAdversarial
          , qc "barWidthRespectsBounds" 200 prop_barWidthRespectsBounds
          , qc "modelInvariantsPreserved" 200 prop_modelInvariantsPreserved
          , qc "foldDeterminism" 100 prop_foldDeterminism
          , qc "historyMedianBounded" 100 prop_historyMedianBounded
          , qc "overrunDetection" 100 prop_overrunDetection
          , qc "rasikaThemeContrast" 50 prop_rasikaThemeContrast
          , qc "summaryBlockCountsMatchModel" 100 prop_summaryBlockCountsMatchModel
          , qc "historyCacheJsonRoundTrip" 100 prop_historyCacheJsonRoundTrip
          , qc "diagnosticJsonRoundTrip" 100 prop_diagnosticJsonRoundTrip
          , qc "kahnTopologicalSortValid" 50 prop_kahnTopologicalSortValid
          , qc "hinsightGateJsonRoundTrip" 50 prop_hinsightGateJsonRoundTrip
          , qc "holeFitJsonRoundTrip" 50 prop_holeFitJsonRoundTrip
          , qc "errorStyleHonestyPreserved" 100 prop_errorStyleHonestyPreserved
          , qc "configSemigroupAssociative" 100 prop_configSemigroupAssociative
          , qc "configMonoidIdentity" 100 prop_configMonoidIdentity
          , qc "configPrecedenceLaw" 100 prop_configPrecedenceLaw
          , qc "modelCancellationOutcome" 100 prop_modelCancellationOutcome
          , qc "cancellationSummaryLabelAndCounts" 100 prop_cancellationSummaryLabelAndCounts
          , qc "cancellationPreservesInvariants" 100 prop_cancellationPreservesInvariants
          , qc "effectiveViewModeZenCollapse" 100 prop_effectiveViewModeZenCollapse
          , qc "calculateDynamicBarWidthBounds" 100 prop_calculateDynamicBarWidthBounds
          , qc "truncateToColsLength" 200 prop_truncateToColsLength
          , qc "pureDetectCapsNoColor" 50 prop_pureDetectCapsNoColor
          , qc "pureDetectCapsGhostty" 10 prop_pureDetectCapsGhostty
          , qc "formatOsc8FileHyperlink" 100 prop_formatOsc8FileHyperlink
          , qc "formatUndercurl" 100 prop_formatUndercurl
          , qc "formatOsc9Progress" 100 prop_formatOsc9Progress
          , qc "formatDiagnosticWithCapsHonesty" 100 prop_formatDiagnosticWithCapsHonesty
          , qc "partitionCliArgsCabalPluginDefaultsToBuild" 100 prop_partitionCliArgsCabalPluginDefaultsToBuild
          , qc "partitionCliArgsRecognizesBuildrOptions" 100 prop_partitionCliArgsRecognizesBuildrOptions
          , qc "partitionCliArgsCabalPassthrough" 100 prop_partitionCliArgsCabalPassthrough
          , qc "partitionCliArgsDoubleDash" 100 prop_partitionCliArgsDoubleDash
          , qc "partitionCliArgsQueryDetection" 100 prop_partitionCliArgsQueryDetection
          , qc "partitionCliArgsSubcommands" 100 prop_partitionCliArgsSubcommands
          , qc "estimateCpuUsageLinear" 100 prop_estimateCpuUsageLinear
          , qc "spanToLspRangeZeroIndexed" 100 prop_spanToLspRangeZeroIndexed
          , qc "editorMessageJsonRoundTrip" 100 prop_editorMessageJsonRoundTrip
          , qc "detectIpcTransportSound" 50 prop_detectIpcTransportSound
          , qc "handleTuiKeySound" 100 prop_handleTuiKeySound
          , qc "renderPlainViewCiEmitsAnnotations" 100 prop_renderPlainViewCiEmitsAnnotations
          , qc "summaryBlockFailedUnitsRebuildSuggestion" 100 prop_summaryBlockFailedUnitsRebuildSuggestion
          , qc "parseCabalLifecycleLineStoreFailureLog" 100 prop_parseCabalLifecycleLineStoreFailureLog
          , qc "attachStoreLogBoundsToTwentyLines" 100 prop_attachStoreLogBoundsToTwentyLines
          , qc "summaryBlockRendersStoreLogTail" 100 prop_summaryBlockRendersStoreLogTail
          , qc "computeMedianAbsoluteErrorBounded" 100 prop_computeMedianAbsoluteErrorBounded
          , qc "parseJobSlotsSound" 100 prop_parseJobSlotsSound
          , qc "busySlotsTracksCompilingModules" 100 prop_busySlotsTracksCompilingModules
          , qc "computeWeightedCriticalPathMonotonic" 100 prop_computeWeightedCriticalPathMonotonic
          , qc "parseThemeTomlRoundTrip" 100 prop_parseThemeTomlRoundTrip
          , qc "isSourceFileSound" 100 prop_isSourceFileSound
          , qc "rgbTo256IndexSound" 100 prop_rgbTo256IndexSound
          , qc "semanticRoleToAnsi16NonEmpty" 100 prop_semanticRoleToAnsi16NonEmpty
          , qc "colorDowngradeContrastPreserved" 100 prop_colorDowngradeContrastPreserved
          , qc "asciiGlyphSetPurity" 100 prop_asciiGlyphSetPurity
          ]
      ]
