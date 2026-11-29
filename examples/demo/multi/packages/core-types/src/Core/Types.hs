module Core.Types
  ( Severity (..)
  , Payload (..)
  , Envelope (..)
  ) where

import Core.Id (EntityId)
import Core.Clock (Timestamp)
import Data.Text (Text)

data Severity = Info | Warning | Critical
  deriving (Eq, Show)

data Payload = TextPayload !Text | MetricPayload !Double
  deriving (Eq, Show)

data Envelope = Envelope
  { envId        :: !EntityId
  , envTimestamp :: !Timestamp
  , envSeverity  :: !Severity
  , envPayload   :: !Payload
  } deriving (Eq, Show)
