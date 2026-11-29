module Demo.Config
  ( AppConfig (..)
  , defaultConfig
  ) where

import Data.Text (Text)

data AppConfig = AppConfig
  { cfgWorkerCount :: !Int
  , cfgVerbose     :: !Bool
  , cfgEnvironment :: !Text
  } deriving (Eq, Show)

defaultConfig :: AppConfig
defaultConfig = AppConfig
  { cfgWorkerCount = 4
  , cfgVerbose     = False
  , cfgEnvironment = "production"
  }
