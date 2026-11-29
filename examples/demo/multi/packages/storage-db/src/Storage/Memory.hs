module Storage.Memory
  ( MemStore (..)
  , emptyStore
  , insertStore
  ) where

import Core.Id (EntityId (..))
import Core.Types (Envelope (..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)

newtype MemStore = MemStore
  { unStore :: Map.Map Text Envelope
  } deriving (Eq, Show)

emptyStore :: MemStore
emptyStore = MemStore Map.empty

insertStore :: Envelope -> MemStore -> MemStore
insertStore env (MemStore m) =
  let (EntityId k) = envId env
  in MemStore (Map.insert k env m)
