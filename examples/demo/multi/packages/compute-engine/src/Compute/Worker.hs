module Compute.Worker
  ( WorkerPool (..)
  , initPool
  , workerCapacity
  ) where

import Compute.Pipeline (Pipeline)

data WorkerPool = WorkerPool
  { wpWorkers  :: !Int
  , wpPipeline :: !Pipeline
  } deriving (Eq, Show)

initPool :: Int -> Pipeline -> WorkerPool
initPool n pl = WorkerPool (max 1 n) pl

workerCapacity :: WorkerPool -> Int
workerCapacity (WorkerPool n _) = n * 100
