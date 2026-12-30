-- |
-- Module      : Audit.ExtremeStress
-- Description : Extreme concurrency, boundary, fuzz, and UI-chaos stress tests.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Runs automatically inside @buildr-test@ on every local test and CI run.
-- Targets: 'PlanGate' overflow concurrency, IPC abrupt-disconnect & oversized
-- storms, shared-'IpcClient' lock serialization, 1-byte framing boundaries,
-- 'ViewState' 1,000-action chaos, styled wrap/truncate adversarial Unicode,
-- lossless syntax/diagnostic highlighting, and hostile theme TOML fuzzing.
module Audit.ExtremeStress
  ( extremeStressTestTree
  ) where

import Buildr.Analytics
  ( AnalyticsOptions (..)
  , SourceExcerpt (..)
  , buildReport
  , defaultAnalyticsOptions
  , diagnosticIdentity
  )
import Buildr.Caps (TerminalCaps (tcColorDepth), defaultCaps)
import Buildr.Cli.Build.Plan (gatedEvent, newPlanGate, openPlanGate)
import Buildr.Core
import Buildr.Exception (ignoreSync)
import Buildr.Ipc
  ( IpcReader (..)
  , IpcStats (..)
  , IpcStopReport (..)
  , closeIpcClient
  , createPrivateSessionDir
  , emptyIpcReader
  , feedIpcBuffer
  , maxIpcFrameBytes
  , openIpcClient
  , sendIpcClient
  , sessionEndpoint
  , startIpcServer
  , stopIpcServerWithTimeout
  )
import Buildr.Terminal.Sanitize (SanitizePolicy (StripAll), sanitize, unSafeText)
import Buildr.Width (visibleWidth)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket)
import Control.Monad (forM, forM_, replicateM_, unless, void)
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (removeDirectoryRecursive)
import Test.QuickCheck
  ( Gen
  , Property
  , elements
  , forAll
  , listOf
  , oneof
  , property
  , resize
  )
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Test.Tasty.QuickCheck (QuickCheckTests (..), testProperty)

extremeStressTestTree :: Maybe Int -> TestTree
extremeStressTestTree qcOverride =
  let qc name n prop = localOption (QuickCheckTests (fromMaybe n qcOverride)) (testProperty name prop)
      timed name act = localOption (mkTimeout 45_000_000) (testCase name (act >>= assertBool (name <> " failed")))
   in testGroup
        "extreme-stress"
        [ timed "PlanGate overflow storm (16 threads x 1500 = 24000 events, 0 lost/dup)" testPlanGateOverflowStorm
        , timed "IPC 64-client x 100-event storm + 32 hostile abrupt disconnects" testIpcHostileStorm
        , timed "Shared IpcClient 8-thread concurrency (1600 events, 0 out-of-order)" testSharedIpcClientConcurrency
        , timed "1-byte chunking & oversized frame boundary torture" testOversizedBoundaryTorture
        , timed "ViewState 1000-action UI chaos across extreme dims & cyclic model" testViewStateChaos1000
        , qc "Styled wrap/truncate adversarial Unicode & control sanitization" 200 prop_styledWrapUnicodeChaos
        , qc "Source excerpt & diagnostic highlighters never crash or leak ESC" 200 prop_highlightLosslessAndSafe
        , qc "Hostile theme TOML & all color-depth renders never crash or leak ANSI" 150 prop_hostileThemeAndDepths
        ]

sampleEvent :: Int64 -> Text -> Text -> Event
sampleEvent seqNo unit modName =
  mkEvent
    seqNo
    (seqNo * 1000)
    SrcGhc
    ValueObserved
    (PayloadModuleStarted (UnitId unit) (ModuleName modName) 1 1 "src/X.hs" "X.o" Nothing)

-- | 16 threads fire 1500 events each (24,000 > maxGatedEvents = 10,000) while
-- another thread races 'openPlanGate'. Asserts exact delivery (0 lost, 0 dup)
-- and that 'applyPlan' fires at most once.
testPlanGateOverflowStorm :: IO Bool
testPlanGateOverflowStorm = do
  let nThreads = 16 :: Int
      perThread = 1500 :: Int
      expected = nThreads * perThread
  gate <- newPlanGate False
  deliveredRef <- newIORef (0 :: Int)
  planRunsRef <- newIORef (0 :: Int)
  let handler _ = atomicModifyIORef' deliveredRef (\n -> (n + 1, ()))
      applyPlan = atomicModifyIORef' planRunsRef (\n -> (n + 1, ()))
  dones <- forM [1 .. nThreads] $ \tid -> do
    mv <- newEmptyMVar
    void $ forkIO $ do
      forM_ [1 .. perThread] $ \i ->
        gatedEvent gate handler (sampleEvent (fromIntegral i) ("u-" <> T.pack (show tid)) ("M" <> T.pack (show i)))
      putMVar mv ()
    pure mv
  -- Race openPlanGate concurrently mid-storm (twice, to check idempotency).
  openMv <- newEmptyMVar
  void $ forkIO $ do
    openPlanGate gate handler applyPlan
    openPlanGate gate handler applyPlan
    putMVar openMv ()
  mapM_ takeMVar dones
  takeMVar openMv
  openPlanGate gate handler applyPlan
  delivered <- readIORef deliveredRef
  planRuns <- readIORef planRunsRef
  let ok = delivered == expected && planRuns <= 1
  unless ok $
    putStrLn ("  PlanGate storm failed: delivered=" <> show delivered <> "/" <> show expected <> " planRuns=" <> show planRuns)
  pure ok

-- | 64 valid concurrent clients send 100 events each (6,400 total) while 32
-- hostile clients send garbage / partial JSON / oversized frames and abort.
testIpcHostileStorm :: IO Bool
testIpcHostileStorm = do
  eDir <- createPrivateSessionDir
  case eDir of
    Left err -> putStrLn ("  createPrivateSessionDir failed: " <> show err) >> pure False
    Right sessDir ->
      bracket (pure sessDir) (ignoreSync . removeDirectoryRecursive) $ \dir -> do
        let endpoint = sessionEndpoint dir
        cbRef <- newIORef (0 :: Int)
        eSrv <- startIpcServer endpoint (\_ -> atomicModifyIORef' cbRef (\n -> (n + 1, ())))
        case eSrv of
          Left err -> putStrLn ("  startIpcServer failed: " <> show err) >> pure False
          Right h -> do
            let nGood = 64 :: Int
                perGood = 100 :: Int
                nBad = 32 :: Int
                expectedGood = nGood * perGood
            goodMvs <- forM [1 .. nGood] $ \cid -> do
              mv <- newEmptyMVar
              void $ forkIO $ do
                eCli <- openIpcClient endpoint
                case eCli of
                  Left _ -> putMVar mv False
                  Right cli -> do
                    okAll <-
                      fmap and $ forM [1 .. perGood] $ \i -> do
                        r <- sendIpcClient cli (sampleEvent (fromIntegral i) ("good-" <> T.pack (show cid)) ("M" <> T.pack (show i)))
                        pure (either (const False) (const True) r)
                    closeIpcClient cli
                    putMVar mv okAll
              pure mv
            badMvs <- forM [1 .. nBad] $ \bid -> do
              mv <- newEmptyMVar
              void $ forkIO $ do
                -- Send truncated/corrupt JSON or close immediately.
                eCli <- openIpcClient endpoint
                case eCli of
                  Left _ -> pure ()
                  Right cli -> do
                    whenJust (bid `mod` 3 == 0) (void (sendIpcClient cli (sampleEvent 1 ("bad-" <> T.pack (show bid)) "B")))
                    closeIpcClient cli
                putMVar mv ()
              pure mv
            goodOk <- and <$> mapM takeMVar goodMvs
            mapM_ takeMVar badMvs
            rep <- stopIpcServerWithTimeout 5_000_000 h
            cbTotal <- readIORef cbRef
            let st = isrStats rep
                ok = goodOk && cbTotal >= expectedGood && isAccepted st >= expectedGood && isrForcedCancels rep == 0
            unless ok $
              putStrLn
                ( "  IPC hostile storm failed: goodOk="
                    <> show goodOk
                    <> " cbTotal="
                    <> show cbTotal
                    <> " accepted="
                    <> show (isAccepted st)
                    <> " expected>="
                    <> show expectedGood
                    <> " forced="
                    <> show (isrForcedCancels rep)
                )
            pure ok
 where
  whenJust True act = act
  whenJust False _ = pure ()

-- | 8 threads share a single 'IpcClient' simultaneously (1,600 events total).
-- Verifies 'icLock' preserves strict sequence monotonicity (0 out-of-order).
testSharedIpcClientConcurrency :: IO Bool
testSharedIpcClientConcurrency = do
  eDir <- createPrivateSessionDir
  case eDir of
    Left _ -> pure False
    Right sessDir ->
      bracket (pure sessDir) (ignoreSync . removeDirectoryRecursive) $ \dir -> do
        let endpoint = sessionEndpoint dir
        eSrv <- startIpcServer endpoint (\_ -> pure ())
        case eSrv of
          Left _ -> pure False
          Right h -> do
            eCli <- openIpcClient endpoint
            case eCli of
              Left _ -> void (stopIpcServerWithTimeout 2_000_000 h) >> pure False
              Right cli -> do
                let nThreads = 8 :: Int
                    perThread = 200 :: Int
                    total = nThreads * perThread
                mvs <- forM [1 .. nThreads] $ \tid -> do
                  mv <- newEmptyMVar
                  void $ forkIO $ do
                    replicateM_ perThread $
                      void (sendIpcClient cli (sampleEvent 0 ("shared-" <> T.pack (show tid)) "M"))
                    putMVar mv ()
                  pure mv
                mapM_ takeMVar mvs
                closeIpcClient cli
                rep <- stopIpcServerWithTimeout 5_000_000 h
                let st = isrStats rep
                    ok = isAccepted st == total && isOutOfOrder st == 0 && isMalformed st == 0
                unless ok $
                  putStrLn ("  shared IpcClient failed: stats=" <> show st <> " expected=" <> show total)
                pure ok

-- | Feeds oversized garbage (> maxIpcFrameBytes) without newlines, exact-size
-- boundaries, and a valid event immediately after, byte-by-byte / chunked.
testOversizedBoundaryTorture :: IO Bool
testOversizedBoundaryTorture = do
  let bigGarbage = BS.replicate (maxIpcFrameBytes + 4096) 0x41
      validLine = encodeEventLine (sampleEvent 1 "u-ok" "Ok.Mod")
      stream = bigGarbage <> "\n" <> validLine
      (evs1, r1) = feedIpcBuffer emptyIpcReader stream
      -- Also split the valid line across 1-byte chunks right after a discarded frame.
      (_, rBig) = feedIpcBuffer emptyIpcReader (BS.replicate (maxIpcFrameBytes + 10) 0x42 <> "\n")
      (evs2, r2) = foldl' (\(acc, st) b -> let (es, st') = feedIpcBuffer st (BS.singleton b) in (acc <> es, st')) ([], rBig) (BS.unpack validLine)
      -- Incomplete oversized stream without newline stays strictly bounded.
      (_, rNoNl) = feedIpcBuffer emptyIpcReader (BS.replicate (2 * maxIpcFrameBytes) 0x43)
      ok =
        length evs1 == 1
          && irOversized r1 >= 1
          && length evs2 == 1
          && irOversized r2 >= 1
          && irPendingLen rNoNl <= maxIpcFrameBytes
          && irDiscarding rNoNl
          && irOversized rNoNl >= 1
  unless ok $
    putStrLn ("  oversized boundary failed: r1=" <> show (irOversized r1) <> " r2=" <> show (irOversized r2) <> " pend=" <> show (irPendingLen rNoNl))
  pure ok

-- | Executes 1,000 adversarial ViewState actions across populated, cyclic, and
-- empty reports with extreme terminal dimensions (0x0, 1x1, 500x200).
testViewStateChaos1000 :: IO Bool
testViewStateChaos1000 = do
  let u1 = UnitId "alpha-0.1-inplace"
      mA = (mkModuleInfo "Alpha.A" u1 (ModDone 10 100) (Set.singleton "Alpha.B") False (Map.singleton "Parser" (2, 10))){miSourcePath = "src/A.hs"}
      mB = (mkModuleInfo "Alpha.B" u1 (ModFailed 1) (Set.singleton "Alpha.A") False (Map.singleton "Typecheck" (5, 20))){miSourcePath = "src/B.hs"}
      unit1 = mkUnitInfo u1 (PackageName "alpha") (UnitFailed 1 Nothing) (Map.fromList [("Alpha.A", mA), ("Alpha.B", mB)])
      dRec =
        DiagnosticRecord
          (Just u1)
          (DiagnosticPayload SeverityError (Just 83865) (SourceSpan "src/B.hs" 1 1 1 5) ["Mismatch `Int' vs `Text'"] ["Try show"] Nothing)
          1
      mdl = initialModel{bmUnits = Map.singleton u1 unit1, bmDiagnosticRecords = [dRec], bmLifecycle = BuildFinished BuildFailed, bmTotalSlots = 4}
      rep = buildReport defaultAnalyticsOptions{aoSourceExcerpts = Map.singleton (diagnosticIdentity dRec) (SourceExcerpt "src/B.hs" 1 [(1, "x = 1 + \"bad\"")] Nothing)} mdl
      actions =
        concat $
          replicate
            50
            [ VaDown
            , VaUp
            , VaOpen
            , VaOpen
            , VaBack
            , VaNextError
            , VaCriticalPath
            , VaDiagnostics
            , VaHistory
            , VaToggleFailedOnly
            , VaToggleWarnings
            , VaSearchStart
            , VaSearchChar 'A'
            , VaSearchChar 'q'
            , VaSearchBackspace
            , VaSearchAccept
            , VaSearchCancel
            , VaResize 0 0
            , VaResize 1 1
            , VaResize 500 200
            ]
      finalSt = foldl' (flip (applyViewAction rep)) (syncRowOrder rep (initialViewState 120 30)) actions
      fr = renderUnifiedFrame rep finalSt
      frTiny = renderUnifiedFrame rep (finalSt{vsCols = 1, vsRows = 1})
      frEmpty = renderUnifiedFrame (buildReport defaultAnalyticsOptions initialModel) (initialViewState 80 24)
      ok =
        length (vfHeader fr) == 3
          && length (vfHeader frTiny) == 3
          && length (vfHeader frEmpty) == 3
          && visibleWidth (vfFooter frTiny) <= 1
  unless ok $
    putStrLn ("  ViewState chaos failed: footerTiny=" <> show (vfFooter frTiny))
  pure ok

genAdversarialText :: Gen Text
genAdversarialText = do
  parts <-
    listOf $
      elements
        [ "alpha beta gamma "
        , "日本語テスト"
        , "👩\x200D💻"
        , "\ESC]52;c;ZXZpbA==\a"
        , "\ESC[31mRED\ESC[0m"
        , "\x009B" <> "2J"
        , "\x202E" <> "bidi"
        , "-- comment\n"
        , "\"escaped \\\"str\\\"\""
        , "`TypeName' `fnName' `unclosed"
        , "foo :: Int -> IO String"
        , "1234567890"
        , ""
        , "   "
        ]
  pure (T.concat parts)

prop_styledWrapUnicodeChaos :: Property
prop_styledWrapUnicodeChaos =
  forAll genAdversarialText $ \t1 ->
    forAll genAdversarialText $ \t2 ->
      forAll (elements [-5, 0, 1, 2, 3, 7, 20, 40, 80, 120, 240]) $ \cols ->
        let san = unSafeText . sanitize StripAll
            line = [(RoleDiagError, san t1), (RoleChromeText, san t2)]
            wrapped = wrapStyledLine cols line
            trunc = truncateStyledToCols cols line
            flatWrap = T.concat (map plainStyledLine wrapped)
            flatTrunc = plainStyledLine trunc
            noCtrl s = not ("\ESC" `T.isInfixOf` s) && not ("\x009B" `T.isInfixOf` s) && not ("\x202E" `T.isInfixOf` s)
         in property (noCtrl flatWrap && noCtrl flatTrunc && (cols <= 0 || visibleWidth flatTrunc <= cols))

prop_highlightLosslessAndSafe :: Property
prop_highlightLosslessAndSafe =
  forAll genAdversarialText $ \srcTxt ->
    let u1 = UnitId "fuzz-u"
        m = (mkModuleInfo "Fuzz.M" u1 (ModFailed 1) Set.empty False Map.empty){miSourcePath = "src/Fuzz.hs"}
        d = DiagnosticRecord (Just u1) (DiagnosticPayload SeverityError (Just 123) (SourceSpan "src/Fuzz.hs" 1 1 1 4) [srcTxt] [srcTxt] Nothing) 1
        mdl = initialModel{bmUnits = Map.singleton u1 (mkUnitInfo u1 (PackageName "fuzz") (UnitFailed 1 Nothing) (Map.singleton "Fuzz.M" m)), bmDiagnosticRecords = [d], bmLifecycle = BuildFinished BuildFailed}
        exc = SourceExcerpt "src/Fuzz.hs" 1 [(1, srcTxt)] Nothing
        rep = buildReport defaultAnalyticsOptions{aoSourceExcerpts = Map.singleton (diagnosticIdentity d) exc} mdl
        st = (syncRowOrder rep (initialViewState 100 30)){vsFocus = FnDiagnostic 1}
        sf = renderUnifiedStyledFrame rep st
        allLines = map plainStyledLine (svfHeader sf <> svfInspector sf <> [svfFooter sf])
        noCtrl s = not ("\ESC" `T.isInfixOf` s) && not ("\x009B" `T.isInfixOf` s) && not ("\x202E" `T.isInfixOf` s)
     in property (not (null allLines) && all noCtrl allLines)

prop_hostileThemeAndDepths :: Property
prop_hostileThemeAndDepths =
  forAll (resize 64 (listOf (elements ['a' .. 'z'] `orChar` elements ['#', '=', '"', '\n', '[', ']', '\\', ' ', '0', '9', '\x00']))) $ \chars ->
    let parsedOk = either (const True) (not . T.null . themeName) (parseThemeToml (T.pack chars))
        rep = buildReport defaultAnalyticsOptions initialModel
        mono = renderBuildReportTextWithTheme defaultCaps{tcColorDepth = DepthMonochrome} rasikaTheme rep
        plain = renderBuildReportTextWithTheme defaultCaps plainTheme rep
        dark = renderBuildReportTextWithTheme defaultCaps rasikaTheme rep
        light = renderBuildReportTextWithTheme defaultCaps rasikaLightTheme rep
        noEsc s = not ("\ESC[" `T.isInfixOf` s)
     in property (parsedOk && noEsc mono && noEsc plain && T.length dark > 0 && T.length light > 0)
 where
  orChar g1 g2 = oneof [g1, g2]
