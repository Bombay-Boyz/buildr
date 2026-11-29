module Crypto.Token
  ( Token (..)
  , generateToken
  ) where

import Core.Clock (Timestamp (..))
import Crypto.Hash (Hash (..))
import Data.Text (Text)
import qualified Data.Text as T

newtype Token = Token { unToken :: Text }
  deriving (Eq, Show)

generateToken :: Hash -> Timestamp -> Token
generateToken (Hash h) (Timestamp ts) =
  Token ("tok_" <> h <> "_" <> T.pack (show ts))
