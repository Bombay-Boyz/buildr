-- |
-- Module      : Buildr.View
-- Description : Pure view renderers for Graph, Zen, Mosaic, Plain, and Linear modes.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Barrel module dispatching across 'Buildr.View.Graph', 'Buildr.View.Zen',
-- 'Buildr.View.Mosaic', 'Buildr.View.Plain', 'Buildr.View.Summary', and
-- 'Buildr.Dashboard'. Every view is total, stack-safe, and independent of IO.
module Buildr.View
  ( -- * View Modes
    ViewMode (..)
    -- * View Dispatcher
  , renderView
  , renderViewThemed
  , renderViewSelected
  , renderViewSelectedThemed
  , renderViewWithDims
  , renderViewWithDimsThemed
  , renderViewWithDimsAndCaps
    -- * Specific Renderers
  , renderGraphView
  , renderGraphViewThemed
  , renderGraphViewSelected
  , renderGraphViewSelectedThemed
  , renderGraphViewWithDims
  , renderGraphViewWithDimsThemed
  , renderGraphViewWithDimsAndCaps
  , renderGraphViewWithHistory
  , renderUnitSummary
  , renderUnitSummaryThemed
  , renderUnitSummaryWithWidth
  , renderUnitSummaryWithWidthThemed
  , renderUnitSummaryWithWidthAndCaps
  , renderOverallBar
  , renderOverallBarThemed
  , renderOverallBarWithWidth
  , renderOverallBarWithWidthThemed
  , renderOverallBarWithWidthAndCaps
  , renderWeightedOverallBar
  , renderSparkline
  , renderZenView
  , renderZenViewThemed
  , renderZenViewWithCaps
  , renderMosaicView
  , renderMosaicViewThemed
  , renderMosaicViewWithDims
  , renderMosaicViewWithDimsThemed
  , renderMosaicViewWithDimsAndCaps
  , renderMosaicViewWithDuration
  , renderPlainView
  , renderPlainViewCi
  , renderLinearView
  , renderTimeline
    -- * Summary Block (§16)
  , renderSummaryBlock
  , renderSummaryBlockThemed
  , renderSummaryBlockWithCaps
  , computeHeaviestModule
  , computeSlowestModule
  , computeCriticalPath
  , computeWeightedCriticalPath
  , diagnosticDigest
  , formatDurationMs
  , formatBytes
  , isNoOpBuild
  , renderNoOpLine
    -- * Themed Styling Helpers
  , paintRole
  , paintRoleWithCaps
  , paintBold
  , paintBoldWithCaps
  , roleForVisual
  , renderColoredBar
  , renderColoredBarWithCaps
  ) where

import Buildr.Caps
  ( TerminalCaps(tcGlyphSet)
  , TerminalDimensions(tdCols)
  , defaultCaps
  , defaultDimensions
  , effectiveViewMode
  )
import Buildr.Dashboard ( defaultDashboardOptions, renderDashboard )
import Buildr.Grammar ( ViewMode(..), asciiFor )
import Buildr.Model ( BuildModel, bmFinality )
import Buildr.Theme ( Theme, rasikaTheme )
import Buildr.View.Common
import Buildr.View.Graph
import Buildr.View.Mosaic
import Buildr.View.Plain
import Buildr.View.Summary
import Buildr.View.Timeline ( renderTimeline )
import Buildr.View.Zen
import Buildr.Width ( truncateToCols )
import Data.Text ( Text )

-- | Top-level view rendering function dispatching purely by mode using default Rasika theme.
renderView :: ViewMode -> BuildModel -> Text
renderView = renderViewThemed rasikaTheme

-- | Formats view with a specific theme.
renderViewThemed :: Theme -> ViewMode -> BuildModel -> Text
renderViewThemed theme mode = renderViewSelectedThemed theme mode Nothing

-- | Formats view with an optional selected row index using default Rasika theme.
renderViewSelected :: ViewMode -> Maybe Int -> BuildModel -> Text
renderViewSelected = renderViewSelectedThemed rasikaTheme

-- | Formats view with a specific theme and optional selected row index.
renderViewSelectedThemed :: Theme -> ViewMode -> Maybe Int -> BuildModel -> Text
renderViewSelectedThemed theme = renderViewWithDimsThemed theme defaultDimensions

-- | Formats view with dynamic terminal dimensions using default Rasika theme.
renderViewWithDims :: TerminalDimensions -> ViewMode -> Maybe Int -> BuildModel -> Text
renderViewWithDims = renderViewWithDimsThemed rasikaTheme

-- | Formats view with dynamic terminal dimensions and specified theme (§7, §17, §19, §20):
renderViewWithDimsThemed :: Theme -> TerminalDimensions -> ViewMode -> Maybe Int -> BuildModel -> Text
renderViewWithDimsThemed = renderViewWithDimsAndCaps defaultCaps

-- | Formats view with dynamic terminal dimensions, specified theme, and terminal capabilities.
renderViewWithDimsAndCaps :: TerminalCaps -> Theme -> TerminalDimensions -> ViewMode -> Maybe Int -> BuildModel -> Text
renderViewWithDimsAndCaps caps theme dims mode mSel model =
  let gs = tcGlyphSet caps
      cut t = if tdCols dims > 0 then asciiFor gs (truncateToCols (tdCols dims) (asciiFor gs t)) else asciiFor gs t
  in case effectiveViewMode mode dims of
       -- Apply asciiFor both before truncateToCols (so expanded ASCII widths are respected)
       -- and after (so truncateToCols's ellipsis '…' stays pure ASCII under GlyphAscii7; audit F-17)
       ViewZen       -> cut (renderZenViewWithCaps caps theme model)
       ViewGraph     -> asciiFor gs (renderGraphViewWithDimsAndCaps caps theme dims mSel model)
       ViewDashboard -> asciiFor gs (renderDashboard caps theme dims defaultDashboardOptions (bmFinality model) model)
       ViewMosaic    -> asciiFor gs (renderMosaicViewWithDimsAndCaps caps theme dims model)
       ViewPlain     -> asciiFor gs (renderPlainViewWithSet gs model)
       ViewLinear    -> asciiFor gs (renderLinearView model)
