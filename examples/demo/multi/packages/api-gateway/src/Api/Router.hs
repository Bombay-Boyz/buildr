module Api.Router
  ( Route (..)
  , matchRoute
  ) where

import Data.Text (Text)

data Route
  = RouteHealth
  | RouteIngest !Text
  | RouteQuery !Text
  | RouteNotFound
  deriving (Eq, Show)

matchRoute :: Text -> Route
matchRoute path =
  case path of
    "/health" -> RouteHealth
    "/api/v1/ingest" -> RouteIngest "default-channel"
    "/api/v1/query"  -> RouteQuery "all"
    _                -> RouteNotFound
