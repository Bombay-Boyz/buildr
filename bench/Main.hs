-- |
-- Module      : Main
-- Description : tasty-bench entrypoint for B1, B2, and B8 performance benchmarks ().
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Measures buildr's own performance using @tasty-bench@ instead of pass/fail
-- millisecond thresholds inside @cabal test@. CI uploads CSV results as
-- artifacts for regression tracking.
--
-- The B4 transparency correctness invariant (byte-identical artifacts and zero
-- rebuilds) lives in @buildr-test@ so it stays a hard correctness gate.
module Main (main) where

import Buildr.Analytics (buildReport, defaultAnalyticsOptions)
import Buildr.Caps (defaultCaps)
import Buildr.Error (describeIpcError)
import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , Event (..)
  , EventPayload (..)
  , EventSource (..)
  , ModuleName (..)
  , PackageName (..)
  , PlanUnit (..)
  , SourceSpan (..)
  , UnitId (..)
  , UnitStyle (..)
  , ValueKind (..)
  , mkEvent
  )
import Buildr.Exception (ignoreSync)
import Buildr.Ipc
  ( IpcServerHandle
  , createPrivateSessionDir
  , sendIpcEvent
  , sessionEndpoint
  , startIpcServer
  , stopIpcServer
  )
import Buildr.Model (BuildModel, applyEvent, initialModel)
import Buildr.Render.Diagnostic (formatDiagnostic)
import Buildr.Text (renderBuildReportText)
import Buildr.View.Render (StyledViewFrame (..), ViewFrame (..), plainStyledLine, renderUnifiedFrame, renderUnifiedStyledFrame)
import Buildr.View.State (initialViewState, syncRowOrder)
import Control.DeepSeq (NFData (..))
import Fixture (buildEvents, modelOf)
import Control.Concurrent (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, evaluate, throwIO)
import Data.Int (Int64)
import Data.Text qualified as T
import System.Directory (removeDirectoryRecursive)
import System.Timeout (timeout)
import Test.Tasty.Bench (bench, bgroup, defaultMain, env, whnf, whnfIO)

main :: IO ()
main = do
  let diags200 = sampleDiagnostics 200
  _ <- evaluate (length diags200)
  model1000 <- evaluate buildModel1000
  bracket setupIpc teardownIpc $ \(sessDir, _srv, var) ->
    defaultMain
      [ bgroup
          "B1-diagnostic-pipeline"
          [ bench "single-event-format-zen" $ whnf runB1Single sampleDiag
          , bench "batch-200" $ whnfIO (runB1Batch diags200)
          ]
      , bench "B2-ipc-event-roundtrip-100" $
          whnfIO (runB2RoundTrips (sessionEndpoint sessDir) var 100)
      , bgroup
          "S1-scaling"
          [ bgroup (show (10 * n) <> "-modules")
              [ bench "ingest-events" $ whnf modelOf (buildEvents 10 n)
              , env (pure (TickInput (modelOf (buildEvents 10 n)))) $ \ ~(TickInput m) ->
                  bench "one-ui-tick" $ whnf tick m
              ]
          | n <- [10, 100, 500]
          ]
      , bgroup
          "B8-render-1000-modules"
          [ bench "text-report" $ whnf (T.length . renderBuildReportText defaultCaps . buildReport defaultAnalyticsOptions) model1000
          , bench "unified-frame" $ whnf (\m -> length (vfTree (renderUnifiedFrame (buildReport defaultAnalyticsOptions m) (initialViewState 120 40)))) model1000
          ]
      ]

newtype TickInput = TickInput BuildModel

instance NFData TickInput where
  rnf (TickInput m) = m `seq` ()

-- | What the live UI does every 80 ms: rebuild the report, lay out the frame
-- and force every visible character.
tick :: BuildModel -> Int
tick m =
  let r = buildReport defaultAnalyticsOptions m
      f = renderUnifiedStyledFrame r (syncRowOrder r (initialViewState 120 40))
      ls = svfHeader f <> [l | (_, l, _) <- svfTree f] <> [l | (l, _, _) <- svfInspectorRows f]
   in sum [T.length (plainStyledLine l) | l <- ls]

sampleDiag :: DiagnosticPayload
sampleDiag =
  DiagnosticPayload
    SeverityError
    (Just 30001)
    (SourceSpan "src/Module1.hs" 2 5 2 20)
    [ "Couldn't match expected type 'Text' with actual type 'String'"
    , "In the expression: putStrLn msg"
    ]
    ["Use Data.Text.pack", "Enable OverloadedStrings"]
    (Just "-Wtype-defaults")

sampleDiagnostics :: Int -> [DiagnosticPayload]
sampleDiagnostics n =
  [ DiagnosticPayload
      SeverityError
      (Just (30000 + i))
      (SourceSpan ("src/Module" <> show i <> ".hs") (i + 1) 5 (i + 1) 20)
      [ "Couldn't match expected type 'Text' with actual type 'String'"
      , "In the expression: putStrLn msg"
      ]
      ["Use Data.Text.pack", "Enable OverloadedStrings"]
      (Just "-Wtype-defaults")
  | i <- [1 .. n]
  ]

runB1Single :: DiagnosticPayload -> Int
runB1Single d =
  let ev = mkEvent 0 0 SrcGhc ValueReported (PayloadDiagnostic (Just "unit-1") d)
      m' = applyEvent initialModel ev
   in T.length (formatDiagnostic d) + T.length (renderBuildReportText defaultCaps (buildReport defaultAnalyticsOptions m'))

runB1Batch :: [DiagnosticPayload] -> IO Int
runB1Batch = go initialModel 0 0
 where
  go _ _ acc [] = pure acc
  go !model !i acc (d : ds) = do
    let ev = mkEvent (i :: Int64) i SrcGhc ValueReported (PayloadDiagnostic (Just "unit-1") d)
    model' <- evaluate (applyEvent model ev)
    n1 <- evaluate (T.length (formatDiagnostic d))
    n2 <- evaluate (T.length (renderBuildReportText defaultCaps (buildReport defaultAnalyticsOptions model')))
    go model' (i + 1) (acc + n1 + n2) ds

setupIpc :: IO (FilePath, IpcServerHandle, MVar ())
setupIpc = do
  dirE <- createPrivateSessionDir
  case dirE of
    Left err -> throwIO (userError ("IPC session dir failed: " <> T.unpack (describeIpcError err)))
    Right sessDir -> do
      var <- newEmptyMVar
      srvE <- startIpcServer (sessionEndpoint sessDir) (\_ -> putMVar var ())
      case srvE of
        Left err -> do
          ignoreSync (removeDirectoryRecursive sessDir)
          throwIO (userError ("IPC server failed: " <> T.unpack (describeIpcError err)))
        Right srv -> pure (sessDir, srv, var)

teardownIpc :: (FilePath, IpcServerHandle, MVar ()) -> IO ()
teardownIpc (sessDir, srv, _) = do
  ignoreSync (stopIpcServer srv)
  ignoreSync (removeDirectoryRecursive sessDir)

runB2RoundTrips :: FilePath -> MVar () -> Int -> IO Int
runB2RoundTrips endpoint var count = go 1 0
 where
  go !i !acc
    | i > count = pure acc
    | otherwise = do
        let ev :: Event
            ev =
              mkEvent
                (fromIntegral i)
                0
                SrcGhc
                ValueObserved
                (PayloadModuleStarted "u1" (ModuleName ("Mod." <> T.pack (show i))) i count ("src/Mod" <> show i <> ".hs") ("obj" <> show i <> ".o") Nothing)
        sendRes <- sendIpcEvent endpoint ev
        case sendRes of
          Left err -> throwIO (userError ("IPC send failed: " <> T.unpack (describeIpcError err)))
          Right () -> do
            mGot <- timeout 2_000_000 (takeMVar var)
            case mGot of
              Nothing -> throwIO (userError "IPC receive timed out after 2s")
              Just () -> go (i + 1) (acc + 1)

buildModel1000 :: BuildModel
buildModel1000 =
  let unitCount = 20 :: Int
      modsPerUnit = 50 :: Int
      units =
        [ PlanUnit (UnitId ("u-" <> T.pack (show u))) (PackageName ("pkg-" <> T.pack (show u))) "0.1.0" "lib" StyleLocal [] Nothing
        | u <- [1 .. unitCount]
        ]
      planEvent = mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady units)
      startEvents =
        [ mkEvent
            (fromIntegral (u * 1000 + m))
            0
            SrcGhc
            ValueObserved
            ( PayloadModuleStarted
                (UnitId ("u-" <> T.pack (show u)))
                (ModuleName ("Module." <> T.pack (show u) <> "." <> T.pack (show m)))
                m
                modsPerUnit
                ("src/Mod" <> show m <> ".hs")
                ("Mod" <> show m <> ".o")
                Nothing
            )
        | u <- [1 .. unitCount]
        , m <- [1 .. modsPerUnit]
        ]
   in foldl' applyEvent (applyEvent initialModel planEvent) startEvents
