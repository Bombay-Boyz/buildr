module Main (main) where

import Api.Handler (handleRequest)
import Compute.Pipeline (Pipeline (..))
import Core.Clock (currentTimestamp)
import Core.Id (mkEntityId)
import Crypto.Hash (computeHash)
import Storage.Memory (emptyStore)
import qualified Data.Text.IO as TIO

main :: IO ()
main = do
  TIO.putStrLn "=== Multi-Package Demo Service Initialized ==="
  let basePipe = Pipeline "demo-pipeline" emptyStore
      (res1, pipe1) = handleRequest "/health" basePipe
      (res2, pipe2) = handleRequest "/api/v1/ingest" pipe1
      (res3, _)     = handleRequest "/health" pipe2
  TIO.putStrLn ("1. " <> res1)
  TIO.putStrLn ("2. " <> res2)
  TIO.putStrLn ("3. " <> res3)
  let dummyId = mkEntityId "system-id"
      h = computeHash dummyId
  putStrLn ("Entity Hash: " ++ show h ++ ", Timestamp: " ++ show currentTimestamp)
