module Core.Id
  ( EntityId (..)
  , mkEntityId
  ) where

import Data.Text (Text)

newtype EntityId = EntityId { unEntityId :: Text }
  deriving (Eq, Ord, Show)

mkEntityId :: Text -> EntityId
mkEntityId = EntityId
