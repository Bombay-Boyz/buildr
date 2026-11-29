module Core.Clock
  ( Timestamp (..)
  , currentTimestamp
  ) where

import Data.Int (Int64)

newtype Timestamp = Timestamp { unTimestamp :: Int64 }
  deriving (Eq, Ord, Show)

currentTimestamp :: Timestamp
currentTimestamp = Timestamp 1700000000000
