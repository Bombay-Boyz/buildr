-- |
-- Module      : Audit.Stress
-- Description : Fast fuzz, outlier, back-pressure, and concurrency stress tests.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Stress
  ( stressTestTree
  ) where

import Buildr.Analytics (buildReport, defaultAnalyticsOptions)
import Buildr.Config (BuildConfig, parseTomlConfig)
import Buildr.Core
import Buildr.Exception (ignoreSync)
import Buildr.History
  ( HistoryCache (hcEntries)
  , HistoryKey (..)
  , emptyHistoryCache
  , insertTiming
  , maxHistoryEntries
  , pruneHistory
  )
import Buildr.Ipc
  ( IpcReader (..)
  , IpcStats (..)
  , IpcStopReport (..)
  , closeIpcClient
  , createPrivateSessionDir
  , emptyIpcReader
  , feedIpcBuffer
  , openIpcClient
  , sendIpcClient
  , sessionEndpoint
  , startIpcServer
  , stopIpcServerWithTimeout
  )
import Buildr.Terminal (TerminalCaps (..), TerminalDimensions (..), formatDiagnosticWithCaps)
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (SomeException, bracket, evaluate, try)
import Control.Monad (forM, unless)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC8
import Data.Char (ord)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import System.Directory (removeDirectoryRecursive)
import System.IO.Unsafe (unsafePerformIO)
import Test.QuickCheck
  ( Gen
  , Property
  , choose
  , elements
  , forAll
  , listOf
  , oneof
  , property
  , resize
  , vectorOf
  , (===)
  )
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Test.Tasty.QuickCheck (QuickCheckTests (..), testProperty)

stressTestTree :: Maybe Int -> TestTree
stressTestTree qcOverride =
  let qc name n prop = localOption (QuickCheckTests (maybe n id qcOverride)) (testProperty name prop)
      timed name act = localOption (mkTimeout 30_000_000) (testCase name (act >>= assertBool (name <> " failed")))
   in testGroup
        "stress-fuzz"
        [ qc "decodeEventLine never throws on adversarial bytes" 300 prop_decodeEventLineNeverThrows
        , qc "feedIpcBuffer chunk-boundary invariance" 200 prop_feedIpcBufferChunkInvariant
        , qc "all views tolerate extreme terminal dimensions" 100 prop_allViewsExtremeDims
        , qc "unicode adversary pure ASCII in monochrome ASCII tier" 150 prop_unicodeAdversaryAsciiPure
        , qc "clock anomalies preserve model invariants" 150 prop_clockAnomaliesPreserved
        , timed "1 MB TOML line returns cleanly without hanging" testLargeTomlBounded
        , timed "slow consumer back-pressure (16 clients x 20 events)" testSlowConsumerBounded
        , timed "true slow consumer (1 s stall every 100 events)" testSlowConsumerStall1s
        , timed "32 concurrent IPC workers (32 clients x 50 events)" testConcurrent32Workers
        , timed "64-client storm with 32 abrupt disconnects & zero valid loss" testClientAbruptDisconnectStorm
        , timed "55k-entry history cache strictly caps at maxHistoryEntries" testLargeHistoryPrunedBounded
        ]

-- | Generates hostile byte sequences: BOM, CRLF, NUL, invalid UTF-8, deep
-- nesting, huge integers, and truncated valid JSON envelopes.
genHostileBytes :: Gen BS.ByteString
genHostileBytes =
  oneof
    [ BS.pack <$> resize 128 (listOf (choose (0, 255)))
    , pure "\xEF\xBB\xBF{\"v\":1,\"seq\":1}\r\n"
    , pure (BSC8.replicate 400 '[' <> BSC8.replicate 400 ']')
    , pure "{\"v\":1,\"seq\":99999999999999999999999999999,\"t\":0,\"src\":\"ghc\",\"valueKind\":\"observed\",\"kind\":\"UnitStarted\",\"unit\":\"u\"}"
    , pure "{\"v\":1,\"seq\":1,\"seq\":2,\"kind\":\"Unknown\",\"x\":\0}"
    , elements
        [ ""
        , "\n"
        , "\r\n"
        , "\xFF\xFE\xFD"
        , "{\"v\":1,\"kind\":\"BuildDone"
        , "{\"v\":1,\"seq\":1,\"t\":0,\"src\":\"ghc\",\"valueKind\":\"observed\",\"kind\":\"ModulePhase\",\"unit\":\"u\",\"module\":\"M\",\"phase\":\"p\",\"ms\":NaN,\"alloc\":-1}"
        ]
    ]

-- | Decoder totality: arbitrary hostile bytes never raise an exception.
prop_decodeEventLineNeverThrows :: Property
prop_decodeEventLineNeverThrows = forAll genHostileBytes $ \bs ->
  let res = unsafePerformIO (try (evaluate (decodeEventLine bs)) :: IO (Either SomeException (Maybe Event)))
   in case res of
        Right _ -> property True
        Left _ -> property False

-- | Split a ByteString at arbitrary cut offsets.
splitAtLengths :: [Int] -> BS.ByteString -> [BS.ByteString]
splitAtLengths _ bs | BS.null bs = []
splitAtLengths [] bs = [bs]
splitAtLengths (n : ns) bs =
  let k = max 1 (n `mod` (BS.length bs + 1))
   in BS.take k bs : splitAtLengths ns (BS.drop k bs)

-- | Chunk invariance: feeding valid + malformed frames in one shot matches
-- feeding them across arbitrary chunk boundaries.
prop_feedIpcBufferChunkInvariant :: Property
prop_feedIpcBufferChunkInvariant =
  forAll (choose (1, 12)) $ \nEvs ->
    forAll (resize 25 (listOf (choose (1, 37)))) $ \cuts ->
      let evs =
            [ mkEvent
                (fromIntegral i)
                (fromIntegral i * 1000)
                SrcGhc
                ValueObserved
                (PayloadModuleStarted "u1" (ModuleName ("M." <> T.pack (show i))) i nEvs "src/M.hs" "M.o" Nothing)
            | i <- [1 .. nEvs]
            ]
          noise = "not-json\n\n{\"v\":99,\"seq\":1}\n"
          stream = BS.concat (map encodeEventLine evs) <> noise
          chunks = splitAtLengths cuts stream
          (oneShotEvs, oneShotSt) = feedIpcBuffer emptyIpcReader stream
          step (accEvs, st) ch =
            let (e', st') = feedIpcBuffer st ch
             in (accEvs <> e', st')
          (chunkEvs, chunkSt) = foldl' step ([], emptyIpcReader) chunks
       in (chunkEvs, irMalformed chunkSt, irOversized chunkSt, irOutOfOrder chunkSt)
            === (oneShotEvs, irMalformed oneShotSt, irOversized oneShotSt, irOutOfOrder oneShotSt)

-- | Extreme terminal dimensions must never throw across any view mode.
prop_allViewsExtremeDims :: Property
prop_allViewsExtremeDims =
  forAll
    ( elements
        [ TerminalDimensions 0 0
        , TerminalDimensions 1 1
        , TerminalDimensions 3 200
        , TerminalDimensions 200 3
        , TerminalDimensions 1 200
        , TerminalDimensions 7 13
        , TerminalDimensions 24 80
        ]
    )
    $ \dims ->
      let m =
            foldEvents
              initialModel
              [ mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady [PlanUnit "u1" "pkg" "0.1.0" "lib" StyleLocal [] Nothing])
              , mkEvent 2 10 SrcGhc ValueObserved (PayloadModuleStarted "u1" "Mod.A" 1 1 "src/A.hs" "A.o" Nothing)
              ]
          caps = TerminalCaps False False False False False DepthMonochrome GlyphAscii7
          rep = buildReport defaultAnalyticsOptions m
          rendered =
            [ renderBuildReportText caps rep
            , T.unlines (vfHeader (renderUnifiedFrame rep (initialViewState (tdCols dims) (tdRows dims))))
            ]
          res = unsafePerformIO (try (evaluate (sum (map T.length rendered))) :: IO (Either SomeException Int))
       in case res of
            Right _ -> property True
            Left _ -> property False

-- | Adversarial Unicode and control characters never leak raw controls or
-- non-ASCII bytes in monochrome ASCII mode.
prop_unicodeAdversaryAsciiPure :: Property
prop_unicodeAdversaryAsciiPure =
  let hostile =
        oneof
          [ pure "e\x0301\x1F468\x200D\x1F4BB\x202E"
          , pure "\ESC[31mred\ESC]0;evil\BEL\x9B\&31m\0\r\b"
          , pure "日本語العربيةעברית"
          , T.pack <$> vectorOf 40 (elements ['a', 'z', '\ESC', '\0', '\r', '\x7F', '\x9B', 'λ', '█'])
          ]
   in forAll hostile $ \txt ->
        let caps = TerminalCaps False False False False False DepthMonochrome GlyphAscii7
            diag = DiagnosticPayload SeverityError (Just 83865) (SourceSpan "src/A.hs" 1 1 1 5) [txt] [txt] Nothing
            out = formatDiagnosticWithCaps caps ErrorFriendly diag
            okChar c = c == '\n' || c == '\t' || (ord c >= 0x20 && ord c <= 0x7E)
         in property (T.all okChar out)

-- | Backwards, equal, and extreme timestamps never break model invariants;
-- invalid timing lines are rejected cleanly.
prop_clockAnomaliesPreserved :: Property
prop_clockAnomaliesPreserved =
  forAll
    ( elements
        [ (0 :: Int64, 0 :: Int64, 0 :: Int64)
        , (1000, 500, 100)
        , (maxBound - 10, 0, maxBound)
        , (-500, -1000, 500)
        ]
    )
    $ \(t1, t2, t3) ->
      let evs =
            [ mkEvent 1 t1 SrcPlan ValueReported (PayloadPlanReady [PlanUnit "u1" "pkg" "0.1" "lib" StyleLocal [] Nothing])
            , mkEvent 2 t2 SrcGhc ValueObserved (PayloadModuleStarted "u1" "Mod.A" 1 1 "src/A.hs" "A.o" Nothing)
            , mkEvent 3 t3 SrcGhc ValueReported (PayloadModuleFinished "u1" "Mod.A")
            ]
          m = foldEvents initialModel evs
          badTimings =
            all
              (== Nothing)
              [ parseTimingLine "Parser [M]: alloc=10 time=NaN"
              , parseTimingLine "Parser [M]: alloc=10 time=Infinity"
              , parseTimingLine "Parser [M]: alloc=10 time=-Infinity"
              , parseTimingLine "Parser [M]: alloc=10 time=-0.5"
              , parseTimingLine "Parser [M]: alloc=-5 time=1.0"
              ]
       in property (checkModelInvariants m && badTimings)

-- | Large (1 MB) TOML input finishes promptly with either a clean parse error
-- or valid config, never hanging or throwing.
testLargeTomlBounded :: IO Bool
testLargeTomlBounded = do
  let bigLine = "# " <> T.replicate (1024 * 1024) "x" <> "\nview = \"zen\"\n"
  res <- try (evaluate (parseTomlConfig bigLine)) :: IO (Either SomeException (Either T.Text BuildConfig))
  pure $ case res of
    Right (Right _) -> True
    Right (Left _) -> True
    Left _ -> False

-- | Slow IPC consumer (1 ms per event) under 16 concurrent clients × 20 events
-- delivers all 320 events with zero loss, zero malformed, and zero forced cancels.
testSlowConsumerBounded :: IO Bool
testSlowConsumerBounded = do
  eSess <- createPrivateSessionDir
  case eSess of
    Left _ -> pure False
    Right sessDir -> bracket (pure sessDir) (ignoreSync . removeDirectoryRecursive) $ \_ -> do
      let endpoint = sessionEndpoint sessDir
          nClients = 16 :: Int
          nEvents = 20 :: Int
      countRef <- newIORef (0 :: Int)
      eSrv <- startIpcServer endpoint $ \_ -> do
        threadDelay 1_000
        atomicModifyIORef' countRef (\k -> let k' = k + 1 in (k', ()))
      case eSrv of
        Left _ -> pure False
        Right srv -> do
          dones <- forM [1 .. nClients] $ \cid -> do
            v <- newEmptyMVar
            _ <- forkIO $ do
              ok <- bracket (openIpcClient endpoint) (either (const (pure ())) closeIpcClient) $ \case
                Left _ -> pure False
                Right cl -> do
                  rs <- forM [1 .. nEvents] $ \k -> do
                    let ev =
                          mkEvent
                            (fromIntegral k)
                            0
                            SrcGhc
                            ValueObserved
                            (PayloadModuleStarted "u1" (ModuleName ("S" <> T.pack (show cid) <> "." <> T.pack (show k))) k nEvents "src/S.hs" "S.o" Nothing)
                    either (const False) (const True) <$> sendIpcClient cl ev
                  pure (and rs)
              putMVar v ok
            pure v
          oks <- mapM takeMVar dones
          rep <- stopIpcServerWithTimeout 5_000_000 srv
          got <- readIORef countRef
          let st = isrStats rep
          pure
            ( and oks
                && got == nClients * nEvents
                && isAccepted st == nClients * nEvents
                && isMalformed st == 0
                && isOversized st == 0
                && isrForcedCancels rep == 0
            )

-- | True slow consumer: sleeps 1 s on the 100th event across 200 events.
-- Server must drain all 200 events with zero loss, zero malformed, and zero forced cancels.
testSlowConsumerStall1s :: IO Bool
testSlowConsumerStall1s = do
  eSess <- createPrivateSessionDir
  case eSess of
    Left _ -> pure False
    Right sessDir -> bracket (pure sessDir) (ignoreSync . removeDirectoryRecursive) $ \_ -> do
      let endpoint = sessionEndpoint sessDir
          nEvents = 200 :: Int
      countRef <- newIORef (0 :: Int)
      eSrv <- startIpcServer endpoint $ \_ -> do
        n <- atomicModifyIORef' countRef (\k -> let k' = k + 1 in (k', k'))
        if n `mod` 100 == 0 then threadDelay 1_000_000 else pure ()
      case eSrv of
        Left _ -> pure False
        Right srv -> do
          ok <- bracket (openIpcClient endpoint) (either (const (pure ())) closeIpcClient) $ \case
            Left _ -> pure False
            Right cl -> do
              rs <- forM [1 .. nEvents] $ \k -> do
                let ev =
                      mkEvent
                        (fromIntegral k)
                        0
                        SrcGhc
                        ValueObserved
                        (PayloadModuleStarted "u1" (ModuleName ("Stall." <> T.pack (show k))) k nEvents "src/S.hs" "S.o" Nothing)
                either (const False) (const True) <$> sendIpcClient cl ev
              pure (and rs)
          rep <- stopIpcServerWithTimeout 5_000_000 srv
          got <- readIORef countRef
          let st = isrStats rep
          pure
            ( ok
                && got == nEvents
                && isAccepted st == nEvents
                && isMalformed st == 0
                && isOversized st == 0
                && isrForcedCancels rep == 0
            )

-- | 32 concurrent workers hammering a shared IPC server and closing cleanly.
testConcurrent32Workers :: IO Bool
testConcurrent32Workers = do
  eSess <- createPrivateSessionDir
  case eSess of
    Left _ -> pure False
    Right sessDir -> bracket (pure sessDir) (ignoreSync . removeDirectoryRecursive) $ \_ -> do
      let endpoint = sessionEndpoint sessDir
          nClients = 32 :: Int
          nEvents = 50 :: Int
      seenRef <- newIORef (Map.empty :: Map.Map T.Text Int)
      let onEv ev = case eventPayload ev of
            PayloadModuleStarted _ (ModuleName m) _ _ _ _ _ ->
              let cidTxt = T.takeWhile (/= '.') m
               in atomicModifyIORef' seenRef (\mp -> (Map.insertWith (+) cidTxt 1 mp, ()))
            _ -> pure ()
      eSrv <- startIpcServer endpoint onEv
      case eSrv of
        Left _ -> pure False
        Right srv -> do
          dones <- forM [1 .. nClients] $ \cid -> do
            v <- newEmptyMVar
            _ <- forkIO $ do
              ok <- bracket (openIpcClient endpoint) (either (const (pure ())) closeIpcClient) $ \case
                Left _ -> pure False
                Right cl -> do
                  rs <- forM [1 .. nEvents] $ \k -> do
                    let ev =
                          mkEvent
                            (fromIntegral k)
                            0
                            SrcGhc
                            ValueObserved
                            (PayloadModuleStarted "u1" (ModuleName ("W" <> T.pack (show cid) <> "." <> T.pack (show k))) k nEvents "src/W.hs" "W.o" Nothing)
                    either (const False) (const True) <$> sendIpcClient cl ev
                  pure (and rs)
              putMVar v ok
            pure v
          oks <- mapM takeMVar dones
          rep <- stopIpcServerWithTimeout 5_000_000 srv
          seen <- readIORef seenRef
          let st = isrStats rep
              missing = ["W" <> T.pack (show cid) | cid <- [1 .. nClients], Map.findWithDefault 0 ("W" <> T.pack (show cid)) seen /= nEvents]
              ok =
                and oks
                  && isAccepted st == nClients * nEvents
                  && isMalformed st == 0
                  && isOversized st == 0
                  && null (isrWorkerFailures rep)
                  && isrForcedCancels rep == 0
          unless ok $
            putStrLn
              ( "  32-worker failure: oks="
                  <> show (length (filter id oks))
                  <> "/"
                  <> show nClients
                  <> " stats="
                  <> show st
                  <> " cbTotal="
                  <> show (sum (Map.elems seen))
                  <> " missing="
                  <> show (map (\k -> (k, Map.findWithDefault 0 k seen)) missing)
                  <> " workerFailures="
                  <> show (isrWorkerFailures rep)
                  <> " forcedCancels="
                  <> show (isrForcedCancels rep)
              )
          pure ok

-- | 64 concurrent clients: 32 send 50 valid events each while 32 connect and
-- disconnect immediately (simulating crashed/SIGKILLed wrappers). Server must
-- deliver all 1,600 valid events without losing a single frame or hanging.
testClientAbruptDisconnectStorm :: IO Bool
testClientAbruptDisconnectStorm = do
  eSess <- createPrivateSessionDir
  case eSess of
    Left _ -> pure False
    Right sessDir -> bracket (pure sessDir) (ignoreSync . removeDirectoryRecursive) $ \_ -> do
      let endpoint = sessionEndpoint sessDir
          nGood = 32 :: Int
          nBad = 32 :: Int
          nEvents = 50 :: Int
      eSrv <- startIpcServer endpoint (\_ -> pure ())
      case eSrv of
        Left _ -> pure False
        Right srv -> do
          goodDones <- forM [1 .. nGood] $ \cid -> do
            v <- newEmptyMVar
            _ <- forkIO $ do
              ok <- bracket (openIpcClient endpoint) (either (const (pure ())) closeIpcClient) $ \case
                Left _ -> pure False
                Right cl -> do
                  rs <- forM [1 .. nEvents] $ \k -> do
                    let ev =
                          mkEvent
                            (fromIntegral k)
                            0
                            SrcGhc
                            ValueObserved
                            (PayloadModuleStarted "u1" (ModuleName ("G" <> T.pack (show cid) <> "." <> T.pack (show k))) k nEvents "src/G.hs" "G.o" Nothing)
                    either (const False) (const True) <$> sendIpcClient cl ev
                  pure (and rs)
              putMVar v ok
            pure v
          badDones <- forM [1 .. nBad] $ \_ -> do
            v <- newEmptyMVar
            _ <- forkIO $ do
              bracket (openIpcClient endpoint) (either (const (pure ())) closeIpcClient) (\_ -> pure ())
              putMVar v True
            pure v
          goodOks <- mapM takeMVar goodDones
          _ <- mapM takeMVar badDones
          rep <- stopIpcServerWithTimeout 5_000_000 srv
          let st = isrStats rep
              ok =
                and goodOks
                  && isAccepted st == nGood * nEvents
                  && isMalformed st == 0
                  && isOversized st == 0
                  && isrForcedCancels rep == 0
          unless ok $
            putStrLn
              ( "  64-client storm failure: goodOks="
                  <> show (length (filter id goodOks))
                  <> "/"
                  <> show nGood
                  <> " stats="
                  <> show st
                  <> " workerFailures="
                  <> show (isrWorkerFailures rep)
                  <> " forcedCancels="
                  <> show (isrForcedCancels rep)
              )
          pure ok

-- | History cache strictly exceeding maxHistoryEntries (55,000 entries) prunes
-- deterministically down to maxHistoryEntries while keeping active-project keys.
testLargeHistoryPrunedBounded :: IO Bool
testLargeHistoryPrunedBounded = do
  let total = maxHistoryEntries + 5000
      mkKey proj i = HistoryKey proj "u1" ("Mod" <> T.pack (show i)) "9.10.3" "3.16.1.0" "-O1" (Just 4)
      cache =
        foldl'
          ( \c i ->
              let proj = if i <= 100 then "/active" else "/stale"
               in insertTiming (mkKey proj i) (fromIntegral (i `mod` 500 + 1)) 1024 c
          )
          emptyHistoryCache
          [1 .. total]
      pruned = pruneHistory (\k -> hkProjectPath k == "/active") (const True) cache
      entries = hcEntries pruned
      activeKept = all (\i -> Map.member (mkKey "/active" i) entries) [1 .. 100 :: Int]
  pure
    ( Map.size (hcEntries cache) == total
        && Map.size entries == maxHistoryEntries
        && activeKept
    )
