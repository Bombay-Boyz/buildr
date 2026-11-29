module Demo.Parser
  ( parseTaskDefinition
  , parseMetricEntry
  ) where

import Demo.Types (JobId (..), Metric (..), Task (..), TaskStatus (..))
import Data.Text (Text)
import qualified Data.Text as T

parseTaskDefinition :: Text -> Either Text Task
parseTaskDefinition raw =
  case T.splitOn ":" (T.strip raw) of
    [jid, name] -> Right Task
      { taskId     = JobId (T.strip jid)
      , taskName   = T.strip name
      , taskStatus = TaskPending
      }
    _ -> Left ("Invalid task definition: " <> raw)

parseMetricEntry :: Text -> Maybe Metric
parseMetricEntry raw =
  case T.splitOn "=" (T.strip raw) of
    [name, valStr] ->
      case reads (T.unpack (T.strip valStr)) of
        [(val, "")] -> Just (Metric (T.strip name) val)
        _           -> Nothing
    _ -> Nothing
