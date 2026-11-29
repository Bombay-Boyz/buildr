module Demo.Types
  ( JobId (..)
  , Metric (..)
  , Task (..)
  , TaskStatus (..)
  ) where

import Data.Text (Text)

newtype JobId = JobId { unJobId :: Text }
  deriving (Eq, Ord, Show)

data TaskStatus
  = TaskPending
  | TaskRunning
  | TaskSuccess
  | TaskFailed !Text
  deriving (Eq, Show)

data Task = Task
  { taskId     :: !JobId
  , taskName   :: !Text
  , taskStatus :: !TaskStatus
  } deriving (Eq, Show)

data Metric = Metric
  { metricName  :: !Text
  , metricValue :: !Double
  } deriving (Eq, Show)
