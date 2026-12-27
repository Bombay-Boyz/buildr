-- |
-- Module      : Buildr.Core
-- Description : Narrow stable public API re-exporting events, model, editor, and views.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Core
  ( -- * Stable Public API (audit F-24)
    module Buildr.Dashboard
  , module Buildr.Editor
  , module Buildr.Error
  , module Buildr.Event
  , module Buildr.Grammar
  , module Buildr.Model
  , module Buildr.Render.Diagnostic
  , module Buildr.Theme
  , module Buildr.View

    -- * Versioning
  , buildrVersion
  ) where

import Buildr.Dashboard
import Buildr.Editor
import Buildr.Error
import Buildr.Event
import Buildr.Grammar
import Buildr.Model
import Buildr.Render.Diagnostic
import Buildr.Theme
import Buildr.View
import Data.Text (Text)

-- | Current buildr version string.
buildrVersion :: Text
buildrVersion = "0.1.0.0"
