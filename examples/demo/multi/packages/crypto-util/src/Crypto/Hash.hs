module Crypto.Hash
  ( Hash (..)
  , computeHash
  ) where

import Core.Id (EntityId (..))
import Data.Text (Text)
import qualified Data.Text as T

newtype Hash = Hash { unHash :: Text }
  deriving (Eq, Show)

computeHash :: EntityId -> Hash
computeHash (EntityId raw) = Hash ("sha256-" <> T.reverse raw)
