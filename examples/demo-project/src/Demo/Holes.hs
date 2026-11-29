-- | Intentional demonstration module illustrating typed-holes (§14, §15)
-- and structured warning diagnostics under buildr's Tadka renderer.
module Demo.Holes
  ( demoHoleCandidate
  , formatSampleMessage
  ) where

import Data.Text (Text)
import qualified Data.Text as T

formatSampleMessage :: Text -> Text
formatSampleMessage name = "Hello from " <> T.toUpper name

-- | Uncommenting the line below produces a GHC typed-hole error (_holeCandidate)
-- which buildr captures, extracts candidates for, and provides 1..9 fit selectors.
demoHoleCandidate :: Text -> Text
demoHoleCandidate txt = formatSampleMessage txt
-- demoHoleCandidate txt = _holeCandidate txt
