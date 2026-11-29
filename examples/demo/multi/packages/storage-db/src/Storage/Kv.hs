module Storage.Kv
  ( lookupKey
  , storeSize
  ) where

import Core.Id (EntityId (..))
import Core.Types (Envelope)
import Storage.Memory (MemStore (..))
import qualified Data.Map.Strict as Map

lookupKey :: EntityId -> MemStore -> Maybe Envelope
lookupKey (EntityId k) (MemStore m) = Map.lookup k m

storeSize :: MemStore -> Int
storeSize (MemStore m) = Map.size m
