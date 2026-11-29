module Demo.Engine
  ( PipelineState (..)
  , initPipeline
  , stepPipeline
  ) where

import Demo.Config (AppConfig (..))
import Demo.Parser (parseTaskDefinition)
import Demo.Types (Task (..), TaskStatus (..))
import Data.Text (Text)

data PipelineState = PipelineState
  { psConfig    :: !AppConfig
  , psTasks     :: ![Task]
  , psCompleted :: !Int
  } deriving (Eq, Show)

initPipeline :: AppConfig -> [Text] -> Either Text PipelineState
initPipeline cfg rawTasks = do
  tasks <- mapM parseTaskDefinition rawTasks
  Right PipelineState
    { psConfig    = cfg
    , psTasks     = tasks
    , psCompleted = 0
    }

stepPipeline :: PipelineState -> PipelineState
stepPipeline state =
  let updated = map markDone (psTasks state)
  in state
    { psTasks     = updated
    , psCompleted = length updated
    }
  where
    markDone t = t { taskStatus = TaskSuccess }
