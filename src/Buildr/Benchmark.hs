{-# LANGUAGE DeriveGeneric #-}
-- |
-- Module      : Buildr.Benchmark
-- Description : Automated benchmark and verification suite for B1, B2, B4, and B8 criteria.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Implements the measurable benchmark criteria defined in §5 and §21 of the Vision Document:
--   * B1: In-process diagnostic pipeline latency (event -> model -> formatted
--         diagnostic + Zen frame), p95 < 50 ms. This does NOT include GHC, IPC,
--         or terminal emulator time; it bounds buildr's own share of B1.
--   * B2: IPC event cost: mean wrapper->server round trip per event over a real
--         Unix socket (< 1 ms budget). End-to-end overhead against a bare
--         @cabal build@ is measured by @scripts/bench-overhead.sh@, never here.
--   * B4: Transparency: Byte-identical artifacts and zero rebuilds when alternating buildr on or off.
--   * B8: Render cost per frame at 1,000 modules. The CPU-at-15-fps figure is
--         derived (measured frame cost x 15), and is labelled as such.
--
-- Every timed region forces its result with 'evaluate' on the full rendered
-- 'Text' length (strict Text, so this forces every character) — audit R-02.
module Buildr.Benchmark
  ( -- * Benchmark Types
    BenchmarkOutcome (..)
    -- * Benchmark Runners
  , benchmarkB1DiagnosticLatency
  , benchmarkB2BuildOverhead
  , benchmarkB4Transparency
  , benchmarkB8RedrawCost
  , runAllBenchmarks
    -- * Pure Calculation Helpers
  , calculatePercentile
  , computeBuildOverheadPct
  , estimateCpuUsageAt15Fps
  , throttleMinIntervalMs
  ) where

import Buildr.Caps ( estimateCpuUsageAtTargetFps, renderMinIntervalMs )
import Buildr.Utf8 (writeUtf8File)
import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , EventPayload (..)
  , EventSource (..)
  , ModuleName (..)
  , PackageName (..)
  , UnitId (..)
  , PlanUnit (..)
  , SourceSpan (..)
  , UnitStyle (..)
  , ValueKind (..)
  , mkEvent
  )
import Buildr.Render.Diagnostic (formatDiagnostic)
import Buildr.Error (describeIpcError)
import Buildr.Exception (ignoreSync)
import Buildr.Ipc (createPrivateSessionDir, sendIpcEvent, sessionEndpoint, startIpcServer, stopIpcServer)
import Buildr.Model (applyEvent, initialModel)
import Buildr.Terminal (defaultDimensions)
import Buildr.View
  ( renderGraphViewWithDims
  , renderLinearView
  , renderMosaicViewWithDims
  , renderZenView
  )
import Control.Concurrent (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, evaluate)
import Control.Monad (forM)
import System.Timeout (timeout)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Generics (Generic)
import System.Directory
  ( createDirectoryIfMissing
  , getModificationTime
  , getTemporaryDirectory
  , removeDirectoryRecursive
  )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

-- | Outcome record of an individual benchmark evaluation.
data BenchmarkOutcome = BenchmarkOutcome
  { boCriterion :: !Text
  , boName      :: !Text
  , boTarget    :: !Text
  , boMeasured  :: !Text
  , boPassed    :: !Bool
  , boDetails   :: !Text
  } deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON BenchmarkOutcome
instance Aeson.FromJSON BenchmarkOutcome

-- | Minimum milliseconds interval between frames at 'targetRenderFps' (1000 / 15 = 66.666... ms).
throttleMinIntervalMs :: Double
throttleMinIntervalMs = renderMinIntervalMs

-- | Total percentile calculation on a non-empty list of Doubles.
calculatePercentile :: Double -> [Double] -> Maybe Double
calculatePercentile p xs
  | null xs || p < 0.0 || p > 100.0 = Nothing
  | otherwise =
      let sorted = sort xs
          n = length sorted
          idx = min (n - 1) (max 0 (floor ((p / 100.0) * fromIntegral (n - 1))))
      in safeIndex idx sorted
  where
    safeIndex :: Int -> [a] -> Maybe a
    safeIndex i list
      | i < 0 = Nothing
      | otherwise = case drop i list of
          (y:_) -> Just y
          []    -> Nothing

-- | Pure calculation of percentage build overhead: (overheadNs / baselineNs) * 100.
computeBuildOverheadPct :: Int64 -> Int64 -> Double
computeBuildOverheadPct overheadNs baselineNs
  | baselineNs <= 0 = 0.0
  | otherwise = (fromIntegral overheadNs / fromIntegral baselineNs) * 100.0

-- | Estimates single CPU core percentage consumed at 'targetRenderFps' given average frame time in ms.
-- 15 frames/sec * frameMs / 1000 ms = fraction of 1 core * 100%.
estimateCpuUsageAt15Fps :: Double -> Double
estimateCpuUsageAt15Fps = estimateCpuUsageAtTargetFps

-- | Forces a strict 'Text' completely and returns its length.
forceText :: Text -> IO Int
forceText t = evaluate (T.length t)

-- | B1: in-process diagnostic pipeline latency (p95 < 50 ms).
benchmarkB1DiagnosticLatency :: IO BenchmarkOutcome
benchmarkB1DiagnosticLatency = do
  let sampleCount = 200 :: Int
      diagnostics =
        [ DiagnosticPayload
            SeverityError
            (Just (30000 + i))
            (SourceSpan ("src/Module" <> show i <> ".hs") (i + 1) 5 (i + 1) 20)
            [ "Couldn't match expected type 'Text' with actual type 'String'"
            , "In the expression: putStrLn msg"
            ]
            [ "Use Data.Text.pack", "Enable OverloadedStrings" ]
            (Just "-Wtype-defaults")
        | i <- [1 .. sampleCount]
        ]

  latencies <- measureAll diagnostics initialModel []
  let crit = "B1"; nm = "Diagnostic pipeline latency (in-process)"; tgt = "< 50 ms (p95)"
  case (calculatePercentile 50.0 latencies, calculatePercentile 95.0 latencies, calculatePercentile 99.0 latencies) of
    (Just p50, Just p95, Just p99) ->
      let passed = p95 < 50.0
          measuredStr = showMs p95 <> " (p95)"
          details = T.pack (show sampleCount) <> " samples; p50=" <> showMs p50 <> " p95=" <> showMs p95
                 <> " p99=" <> showMs p99 <> ". Scope: applyEvent + formatDiagnostic + renderZenView, fully forced."
                 <> " Excludes GHC, IPC and terminal time."
      in pure (BenchmarkOutcome crit nm tgt measuredStr passed details)
    _ -> pure (BenchmarkOutcome crit nm tgt "N/A" False "No samples")
  where
    measureAll [] _ acc = pure (reverse acc)
    measureAll (d:ds) model acc = do
      t0 <- getMonotonicTimeNSec
      let ev = mkEvent 0 (fromIntegral t0 :: Int64) SrcGhc ValueReported (PayloadDiagnostic (Just "unit-1") d)
      updatedModel <- evaluate (applyEvent model ev)
      _ <- forceText (formatDiagnostic d)
      _ <- forceText (renderZenView updatedModel)
      t1 <- getMonotonicTimeNSec
      measureAll ds updatedModel (nsToMs (t1 - t0) : acc)

-- | B2: mean per-event IPC round-trip cost over a real Unix socket (< 1 ms).
--
-- No synthetic build durations are used. The figure is a per-event cost; to
-- turn it into a build-overhead percentage you must divide by a /measured/
-- build, which @scripts/bench-overhead.sh@ does with real @cabal build@ runs.
benchmarkB2BuildOverhead :: IO BenchmarkOutcome
benchmarkB2BuildOverhead = do
  let modCount = 500 :: Int
      events = concat
        [ [ mkEvent (fromIntegral i * 2) 0 SrcGhc ValueObserved
              (PayloadModuleStarted "u1" (ModuleName ("Mod." <> T.pack (show i))) i modCount ("src/Mod" <> show i <> ".hs") ("obj" <> show i <> ".o") Nothing)
          , mkEvent (fromIntegral i * 2 + 1) 0 SrcGhc ValueReported
              (PayloadModuleFinished "u1" (ModuleName ("Mod." <> T.pack (show i))))
          ]
        | i <- [1 .. modCount]
        ]
      crit = "B2"; nm = "IPC event cost"; tgt = "< 1 ms/event (mean)"
  dirE <- createPrivateSessionDir
  case dirE of
    Left err -> pure (BenchmarkOutcome crit nm tgt "N/A" False ("IPC session dir failed: " <> describeIpcError err))
    Right sessDir -> bracket (pure sessDir) (ignoreSync . removeDirectoryRecursive) $ \_ -> do
      let sockPath = sessionEndpoint sessDir
      recvVar <- newEmptyMVar :: IO (MVar ())
      startRes <- startIpcServer sockPath (\_ -> putMVar recvVar ())
      case startRes of
        Left err -> pure (BenchmarkOutcome crit nm tgt "N/A" False ("IPC server failed to start: " <> describeIpcError err))
        Right serverHandle -> bracket (pure serverHandle) stopIpcServer $ \_ -> do
          let sendLoop [] acc = pure (Right (reverse acc))
              sendLoop (ev : rest) acc = do
                t0 <- getMonotonicTimeNSec
                sendRes <- sendIpcEvent sockPath ev
                case sendRes of
                  Left err -> pure (Left ("IPC send failed: " <> describeIpcError err))
                  Right () -> do
                    mGot <- timeout 2_000_000 (takeMVar recvVar)
                    case mGot of
                      Nothing -> pure (Left "IPC receive timed out after 2s")
                      Just () -> do
                        t1 <- getMonotonicTimeNSec
                        sendLoop rest (nsToMs (t1 - t0) : acc)
          res <- sendLoop events []
          case res of
            Left errMsg -> pure (BenchmarkOutcome crit nm tgt "N/A" False errMsg)
            Right samples -> do
              let n = length samples
                  mean = sum samples / fromIntegral (max 1 n)
                  p95 = maybe 0 id (calculatePercentile 95.0 samples)
                  passed = n > 0 && mean < 1.0
                  details = T.pack (show n) <> " events (connect, send, server decode, callback); mean="
                         <> showMs mean <> " p95=" <> showMs p95
                         <> ". Not a build-overhead %; see scripts/bench-overhead.sh for real cabal comparison."
              pure (BenchmarkOutcome crit nm tgt (showMs mean <> " (mean)") passed details)

-- | Extracts the interface ABI hash from GHC --show-iface output.
extractAbiHash :: String -> Maybe Text
extractAbiHash out =
  case filter (\l -> "ABI hash:" `T.isInfixOf` l) (T.lines (T.pack out)) of
    (line:_) -> case T.words line of
      (_:_:hashVal:_) -> Just hashVal
      _               -> Nothing
    [] -> Nothing

-- | B4: Transparency verification ensuring byte-identical artifacts and zero rebuilds.
benchmarkB4Transparency :: IO BenchmarkOutcome
benchmarkB4Transparency = do
  tmpBase <- getTemporaryDirectory
  let workDir = tmpBase </> "buildr-transparency-benchmark"
  createDirectoryIfMissing True workDir

  let srcFile = workDir </> "TransparencySample.hs"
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
        , ""
        , "add :: Int -> Int -> Int"
        , "add a b = a + b"
        , ""
        , "value :: Int"
        , "value = 100"
        ]

  writeUtf8File srcFile sourceContent
  createDirectoryIfMissing True d1
  createDirectoryIfMissing True d2
  createDirectoryIfMissing True dAlt

  -- 1. Compile with bare GHC using make mode and -outputdir
  (code1, _, err1) <- readProcessWithExitCode "ghc" ["--make", srcFile, "-outputdir", d1] ""
  -- 2. Compile with buildr-ghc transparent flags (-fdiagnostics-as-json -ddump-timings)
  (code2, _, err2) <- readProcessWithExitCode "ghc" ["--make", srcFile, "-outputdir", d2, "-fdiagnostics-as-json", "-ddump-timings"] ""

  if code1 /= ExitSuccess || code2 /= ExitSuccess
    then do
      cleanup workDir
      let errMsg = "GHC invocation failed: bare=" <> T.pack err1 <> "; wrap=" <> T.pack err2
      pure (BenchmarkOutcome "B4" "Transparency" "Byte-identical & 0 rebuilds" "GHC failure" False errMsg)
    else do
      -- 3. Verify byte-identical .o and identical interface ABI hash
      bareObjBytes <- BS.readFile bareObj
      wrapObjBytes <- BS.readFile wrapObj
      let objIdentical = bareObjBytes == wrapObjBytes

      (_, iface1, _) <- readProcessWithExitCode "ghc" ["--show-iface", bareHi] ""
      (_, iface2, _) <- readProcessWithExitCode "ghc" ["--show-iface", wrapHi] ""
      let mAbi1 = extractAbiHash iface1
          mAbi2 = extractAbiHash iface2
          abiIdentical = mAbi1 == mAbi2 && mAbi1 /= Nothing

      -- 4. Test alternating compilation for zero rebuilds
      _ <- readProcessWithExitCode "ghc" ["--make", srcFile, "-outputdir", dAlt] ""
      modTime1 <- getModificationTime altObj
      -- Immediately run with buildr-ghc flags: GHC must detect artifact is up-to-date and perform zero rebuilds
      _ <- readProcessWithExitCode "ghc" ["--make", srcFile, "-outputdir", dAlt, "-fdiagnostics-as-json", "-ddump-timings"] ""
      modTime2 <- getModificationTime altObj
      let zeroRebuild = modTime1 == modTime2

      cleanup workDir
      let passed = objIdentical && abiIdentical && zeroRebuild
          details = "Object byte-identical: " <> showBool objIdentical
                 <> "; Interface ABI identical: " <> showBool abiIdentical
                 <> "; Zero rebuild on alternating invocation: " <> showBool zeroRebuild
          measuredStr = if passed then "Byte-identical & 0 rebuilds" else "Mismatch"

      pure (BenchmarkOutcome "B4" "Transparency" "Byte-identical & 0 rebuilds" measuredStr passed details)
  where
    showBool True  = "YES"
    showBool False = "NO"

    cleanup dir = ignoreSync (removeDirectoryRecursive dir)

-- | B8: per-frame render cost at 1,000 modules.
benchmarkB8RedrawCost :: IO BenchmarkOutcome
benchmarkB8RedrawCost = do
  let unitCount = 20 :: Int
      modsPerUnit = 50 :: Int
      units =
        [ PlanUnit (UnitId ("u-" <> T.pack (show u))) (PackageName ("pkg-" <> T.pack (show u))) "0.1.0" "lib" StyleLocal [] Nothing
        | u <- [1 .. unitCount]
        ]
      planEvent = mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady units)
      startEvents =
        [ mkEvent (fromIntegral (u * 1000 + m)) 0 SrcGhc ValueObserved
            (PayloadModuleStarted
              (UnitId ("u-" <> T.pack (show u)))
              (ModuleName ("Module." <> T.pack (show u) <> "." <> T.pack (show m)))
              m modsPerUnit
              ("src/Mod" <> show m <> ".hs")
              ("Mod" <> show m <> ".o")
              Nothing)
        | u <- [1 .. unitCount]
        , m <- [1 .. modsPerUnit]
        ]
  model1000 <- evaluate (foldl' applyEvent (applyEvent initialModel planEvent) startEvents)

  let frameIterations = 50 :: Int
      renderers =
        [ ("graph",  \m -> renderGraphViewWithDims defaultDimensions Nothing m)
        , ("zen",    renderZenView)
        , ("mosaic", renderMosaicViewWithDims defaultDimensions)
        , ("linear", renderLinearView)
        ]
  perView <- forM renderers $ \(label, render) -> do
    samples <- forM [1 .. frameIterations] $ \i -> do
      -- Vary the model per frame so GHC cannot share one result across iterations.
      let ev = mkEvent (fromIntegral (900000 + i)) 0 SrcGhc ValueReported
                 (PayloadModuleFinished "u-1" (ModuleName ("Module.1." <> T.pack (show (1 + i `mod` modsPerUnit)))))
      m <- evaluate (applyEvent model1000 ev)
      t0 <- getMonotonicTimeNSec
      _ <- forceText (render m)
      t1 <- getMonotonicTimeNSec
      pure (nsToMs (t1 - t0))
    pure (label :: Text, samples)

  let allSamples = concatMap snd perView
      worstMedian = maximum (0 : [ maybe 0 id (calculatePercentile 50.0 xs) | (_, xs) <- perView ])
      cpuDerived = estimateCpuUsageAt15Fps worstMedian
      passed = not (null allSamples) && cpuDerived < 3.0
      viewStr = T.intercalate ", "
        [ l <> " p50=" <> showMs (maybe 0 id (calculatePercentile 50.0 xs))
             <> " p95=" <> showMs (maybe 0 id (calculatePercentile 95.0 xs))
        | (l, xs) <- perView ]
      details = "1,000 modules, " <> T.pack (show frameIterations) <> " forced frames per view: " <> viewStr
             <> ". CPU% is DERIVED (worst view p50 x 15 fps cap), not measured process CPU;"
             <> " the 15 fps cap itself is enforced by the live loop and is not exercised here."

  pure (BenchmarkOutcome "B8" "Render cost per frame" "derived CPU < 3% at 15 fps"
          (showMs worstMedian <> "/frame worst p50 (~" <> T.pack (show (roundTo 2 cpuDerived)) <> "% CPU, derived)")
          passed details)

-- | Executes the entire automated benchmark verification suite.
runAllBenchmarks :: IO [BenchmarkOutcome]
runAllBenchmarks = do
  b1 <- benchmarkB1DiagnosticLatency
  b2 <- benchmarkB2BuildOverhead
  b4 <- benchmarkB4Transparency
  b8 <- benchmarkB8RedrawCost
  pure [b1, b2, b4, b8]

nsToMs :: (Integral a) => a -> Double
nsToMs ns = fromIntegral ns / 1000000.0

roundTo :: Int -> Double -> Double
roundTo n x =
  let factor = 10.0 ^ n
  in fromIntegral (round (x * factor) :: Integer) / factor

showMs :: Double -> Text
showMs x = T.pack (show (roundTo 3 x)) <> " ms"
