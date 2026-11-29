module Main (main) where

import Demo.Analytics (summarizeMetrics)
import Demo.Config (defaultConfig)
import Demo.Engine (initPipeline, stepPipeline)
import Demo.Holes (formatSampleMessage)
import Demo.Types (Metric (..))
import qualified Data.Text.IO as TIO

main :: IO ()
main = do
  TIO.putStrLn (formatSampleMessage "buildr demo runner")
  let sampleMetrics =
        [ Metric "latency_ms" 1.2
        , Metric "throughput_req_sec" 4500.0
        , Metric "cache_hit_rate" 0.98
        ]
      (tot, avg) = summarizeMetrics sampleMetrics
  putStrLn ("Total: " ++ show tot ++ ", Average: " ++ show avg)

  case initPipeline defaultConfig ["1:build", "2:verify", "3:deploy"] of
    Left err -> putStrLn ("Pipeline initialization failed: " ++ show err)
    Right p  -> do
      let finished = stepPipeline p
      putStrLn ("Pipeline complete. Finished tasks: " ++ show finished)
