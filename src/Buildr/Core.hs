-- |
-- Module      : Buildr.Core
-- Description : Narrow stable public API re-exporting events, model, editor, and views.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Core
  ( -- * Stable Public API (audit F-24)
    module Buildr.Editor
  , module Buildr.Error
  , module Buildr.Event
  , module Buildr.Grammar
  , module Buildr.Model
  , module Buildr.Render.Diagnostic
  , module Buildr.Text
  , module Buildr.Theme
  , module Buildr.View.Render
  , module Buildr.View.State
  , module Buildr.View.Timeline

    -- * Versioning
  , buildrVersion
  ) where

import Buildr.Editor
import Buildr.Error
import Buildr.Event
import Buildr.Grammar
import Buildr.Model
import Buildr.Render.Diagnostic
import Buildr.Text
import Buildr.Theme
import Buildr.View.Render
import Buildr.View.State
import Buildr.View.Timeline
import Data.Text (Text)
import Data.Text qualified as T
import Data.Version (showVersion)
import Paths_buildr (version)

-- | Current buildr version string (sourced from @buildr.cabal@ via @Paths_buildr@).
buildrVersion :: Text
buildrVersion = T.pack (showVersion version)
