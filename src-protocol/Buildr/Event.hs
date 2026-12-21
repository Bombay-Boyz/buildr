-- |
-- Module      : Buildr.Event
-- Description : Event Protocol v1 umbrella re-exporting Protocol, GhcParse, and Validate.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Published Event Protocol v1 specification for build front-ends and compilers.
-- Implementation lives in:
--
--   * "Buildr.Event.Protocol" — wire types, JSON codecs, smart constructors
--   * "Buildr.Event.GhcParse" — GHC/Cabal stdout, timing, and JSON diagnostic parsers
--   * "Buildr.Event.Validate" — strict stream validator
module Buildr.Event
  ( module Buildr.Event.Protocol
  , module Buildr.Event.GhcParse
  , module Buildr.Event.Validate
  ) where

import Buildr.Event.GhcParse
import Buildr.Event.Protocol
import Buildr.Event.Validate
