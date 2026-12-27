-- |
-- Module      : Buildr.Dashboard
-- Description : Pure Rev 1.2 Dashboard projection and responsive terminal renderer.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Barrel re-exporting 'Buildr.Dashboard.Projection' and 'Buildr.Dashboard.Render'.
module Buildr.Dashboard
  ( -- * Options & Defaults
    DashboardOptions (..)
  , defaultDashboardOptions
  , dashboardOptionsFromEvents

    -- * Projection Types
  , PhaseShare (..)
  , CriticalPathInfo (..)
  , CriticalPathResult (..)
  , Topo (..)
  , mkTopo
  , DashboardProjection (..)

    -- * Pure Analytics Helpers
  , deduplicateDiagnostics
  , phaseDistributionLargestRemainder
  , computeDashboardCriticalPath
  , projectDashboard

    -- * Responsive Renderer
  , renderDashboard
  , finalityLabel
  , roundTo10ms
  ) where

import Buildr.Dashboard.Projection
import Buildr.Dashboard.Render
