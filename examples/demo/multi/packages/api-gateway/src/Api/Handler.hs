module Api.Handler
  ( handleRequest
  ) where

import Api.Router (Route (..), matchRoute)
import Compute.Pipeline (Pipeline (..), runPipelineStep)
import Core.Id (mkEntityId)
import Storage.Kv (storeSize)
import Data.Text (Text)
import qualified Data.Text as T

handleRequest :: Text -> Pipeline -> (Text, Pipeline)
handleRequest rawPath pl =
  case matchRoute rawPath of
    RouteHealth ->
      ("OK: healthy, items=" <> T.pack (show (storeSize (plStore pl))), pl)
    RouteIngest ch ->
      let updated = runPipelineStep (mkEntityId ch) "ingest-event" pl
      in ("Ingested to " <> ch, updated)
    RouteQuery q ->
      ("Query results for: " <> q, pl)
    RouteNotFound ->
      ("404: route not found", pl)
