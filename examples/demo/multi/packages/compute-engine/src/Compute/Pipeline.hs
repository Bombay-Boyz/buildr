module Compute.Pipeline
  ( Pipeline (..)
  , runPipelineStep
  ) where

import Core.Clock (currentTimestamp)
import Core.Id (EntityId (..))
import Core.Types (Envelope (..), Payload (..), Severity (..))
import Crypto.Hash (computeHash)
import Crypto.Token (generateToken)
import Storage.Memory (MemStore, insertStore)
import Data.Text (Text)
import qualified Data.Text as T

data Pipeline = Pipeline
  { plName  :: !Text
  , plStore :: !MemStore
  } deriving (Eq, Show)

runPipelineStep :: EntityId -> Text -> Pipeline -> Pipeline
runPipelineStep eid msg (Pipeline name store) =
  let h = computeHash eid
      tok = generateToken h currentTimestamp
      env = Envelope eid currentTimestamp Info (TextPayload (msg <> " [" <> T.pack (show tok) <> "]"))
  in Pipeline name (insertStore env store)
