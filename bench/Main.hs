-- |
-- Module      : Main
-- Description : Entrypoint for the buildr-bench benchmark suite (B1, B2, B4, B8).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Runs the automated benchmark criteria moved out of @buildr-test@ (audit M-04).
-- Migrating to @tasty-bench@ with regression-percentage alerts is tracked in M-14.
module Main (main) where

import Buildr.Benchmark
  ( BenchmarkOutcome (..)
  , calculatePercentile
  , computeBuildOverheadPct
  , runAllBenchmarks
  )
import Control.Monad (forM_)
import qualified Data.Text as T
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  putStrLn "=========================================================="
  putStrLn "  buildr Benchmark Suite (B1, B2, B4, B8)"
  putStrLn "=========================================================="
  let mathOk = checkPureHelpers
  unlessOk "Pure benchmark helpers" mathOk
  outcomes <- runAllBenchmarks
  forM_ outcomes $ \bo -> do
    let statusStr = if boPassed bo then "PASS" else "FAIL"
    putStrLn ("  [" <> T.unpack (boCriterion bo) <> "] " <> T.unpack (boName bo) <> ": " <> statusStr)
    putStrLn ("      Target:   " <> T.unpack (boTarget bo))
    putStrLn ("      Measured: " <> T.unpack (boMeasured bo))
    putStrLn ("      Details:  " <> T.unpack (boDetails bo))
  if mathOk && all boPassed outcomes
    then do
      putStrLn "\nAll benchmark checks PASSED."
      exitSuccess
    else do
      putStrLn "\nBenchmark suite FAILED."
      exitFailure

checkPureHelpers :: Bool
checkPureHelpers =
  let xs = [1.0, 2.0, 3.0, 4.0, 5.0]
      pctOk = calculatePercentile 0.0 xs == Just 1.0
           && calculatePercentile 100.0 xs == Just 5.0
           && calculatePercentile 50.0 [] == Nothing
      ovhOk = computeBuildOverheadPct 0 100 == 0.0
           && computeBuildOverheadPct 50 100 == 50.0
           && computeBuildOverheadPct 50 0 == 0.0
  in pctOk && ovhOk

unlessOk :: String -> Bool -> IO ()
unlessOk _ True = pure ()
unlessOk label False = putStrLn ("  [FAIL] " <> label)
