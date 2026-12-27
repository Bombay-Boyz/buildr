-- |
-- Module      : Buildr.View.Common
-- Description : Shared theming, progress bar, and formatting helpers for views.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.View.Common
  ( paintRole
  , paintRoleWithCaps
  , paintBold
  , paintBoldWithCaps
  , roleForVisual
  , statusToVisual
  , renderColoredBar
  , renderColoredBarWithCaps
  , renderOverallBar
  , renderOverallBarThemed
  , renderOverallBarWithWidth
  , renderOverallBarWithWidthThemed
  , renderOverallBarWithWidthAndCaps
  , renderWeightedOverallBar
  , renderSparkline
  , renderUnitSummary
  , renderUnitSummaryThemed
  , renderUnitSummaryWithWidth
  , renderUnitSummaryWithWidthThemed
  , renderUnitSummaryWithWidthAndCaps
  , formatDurationMs
  , formatBytes
  ) where

import Buildr.Caps (TerminalCaps (..), defaultCaps)
import Buildr.Event (ModuleName, PackageName (..), UnitId)
import Buildr.Grammar
  ( GlyphSet (GlyphAscii7, GlyphBasicUtf8, GlyphRichUnicode)
  , VisualState (..)
  , defaultBarWidth
  , lookupEighth
  , renderBarWithSet
  , renderSegmentedBar
  )
import Buildr.Model
  ( BuildModel (bmUnits)
  , ModuleInfo (miName)
  , ModuleStatus (..)
  , UnitInfo (uiId, uiModules, uiPackage, uiStatus)
  , UnitStatus (UnitBuilding, UnitCompleted, UnitFailed, UnitPlanned, UnitStopped)
  , countModulesByStatus
  , isModuleDone
  )
import Buildr.Theme
  ( ColorDepth (DepthMonochrome)
  , SemanticRole (..)
  , Theme (..)
  , rasikaTheme
  , renderColorByDepth
  , semanticRoleToAnsi16
  )
import Buildr.Width (truncateToCols)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map (elems, findWithDefault, lookup, size)
import Data.Text (Text)
import Data.Text qualified as T (null, pack, replicate)

-- | Colors text using the semantic role resolved against terminal depth capabilities.
paintRoleWithCaps :: TerminalCaps -> Theme -> SemanticRole -> Text -> Text
paintRoleWithCaps caps theme role txt
  | themeName theme == "plain" || tcColorDepth caps == DepthMonochrome = txt
  | otherwise =
      let depth = tcColorDepth caps
       in case Map.lookup role (themePalette theme) of
            Just col ->
              let esc = renderColorByDepth depth col role
               in if T.null esc then txt else esc <> txt <> "\ESC[0m"
            Nothing ->
              let esc = semanticRoleToAnsi16 role
               in if T.null esc then txt else esc <> txt <> "\ESC[0m"

-- | Colors text using a semantic role from the theme with default capabilities.
paintRole :: Theme -> SemanticRole -> Text -> Text
paintRole = paintRoleWithCaps defaultCaps

-- | Colors bold text using semantic role and terminal depth capabilities.
paintBoldWithCaps :: TerminalCaps -> Theme -> SemanticRole -> Text -> Text
paintBoldWithCaps caps theme role txt
  | themeName theme == "plain" || tcColorDepth caps == DepthMonochrome = "\ESC[1m" <> txt <> "\ESC[0m"
  | otherwise =
      let depth = tcColorDepth caps
       in case Map.lookup role (themePalette theme) of
            Just col ->
              let esc = renderColorByDepth depth col role
               in "\ESC[1m" <> esc <> txt <> "\ESC[0m"
            Nothing ->
              let esc = semanticRoleToAnsi16 role
               in "\ESC[1m" <> esc <> txt <> "\ESC[0m"

-- | Colors bold text using a semantic role from the theme with default capabilities.
paintBold :: Theme -> SemanticRole -> Text -> Text
paintBold = paintBoldWithCaps defaultCaps

-- | Maps a visual state to its semantic color role.
roleForVisual :: VisualState -> SemanticRole
roleForVisual = \case
  VisDone -> RoleStateDone
  VisCompiling -> RoleStateCompiling
  VisOverrun -> RoleStateOverrun
  VisNoHistory -> RoleStateWaiting
  VisWaiting -> RoleStateWaiting
  VisSkipped -> RoleStateSkipped
  VisFolded -> RoleChromeAccent
  VisFailed -> RoleStateFailed
  VisBlocked -> RoleStateBlocked
  VisNotReached -> RoleStateNotReached

-- | Maps domain module status to the visual state grammar.
statusToVisual :: ModuleStatus -> VisualState
statusToVisual = \case
  ModPending -> VisWaiting
  ModCompiling _ -> VisCompiling
  ModDone _ _ -> VisDone
  ModSkipped _ -> VisSkipped
  ModFailed _ -> VisFailed
  ModBlocked _ -> VisBlocked
  ModNotReached -> VisNotReached

-- | Formats a fractional progress bar with theme colors and glyph set from caps.
renderColoredBarWithCaps :: TerminalCaps -> Theme -> SemanticRole -> Int -> Double -> Text
renderColoredBarWithCaps caps theme role width ratio
  | width <= 0 = ""
  | tcColorDepth caps == DepthMonochrome || themeName theme == "plain" =
      renderBarWithSet (tcGlyphSet caps) width ratio
  | otherwise =
      let gSet = tcGlyphSet caps
          clamped = max 0.0 (min 1.0 ratio)
       in case gSet of
            GlyphRichUnicode ->
              let totalEighths = round (clamped * fromIntegral (width * 8)) :: Int
                  fullBlocks = min width (totalEighths `div` 8)
                  remEighth = totalEighths `mod` 8
                  emptyBlocks = max 0 (width - fullBlocks - if remEighth > 0 then 1 else 0)
                  fractionChar =
                    if remEighth > 0 && fullBlocks < width
                      then [lookupEighth remEighth]
                      else ""
                  fullStr = T.pack (replicate fullBlocks '█' <> fractionChar)
                  emptyStr = T.pack (replicate emptyBlocks ' ')
                  coloredFull = if T.null fullStr then "" else paintRoleWithCaps caps theme role fullStr
               in "[" <> coloredFull <> emptyStr <> "]"
            GlyphBasicUtf8 ->
              let full = round (clamped * fromIntegral width) :: Int
                  empty = max 0 (width - full)
                  fullStr = T.replicate full "█"
                  emptyStr = T.replicate empty " "
                  coloredFull = if T.null fullStr then "" else paintRoleWithCaps caps theme role fullStr
               in "[" <> coloredFull <> emptyStr <> "]"
            GlyphAscii7 ->
              let full = round (clamped * fromIntegral width) :: Int
                  empty = max 0 (width - full)
                  fullStr = T.replicate full "="
                  emptyStr = T.replicate empty " "
                  coloredFull = if T.null fullStr then "" else paintRoleWithCaps caps theme role fullStr
               in "[" <> coloredFull <> emptyStr <> "]"

-- | Formats a fractional progress bar with theme colors on the filled portion using default capabilities.
renderColoredBar :: Theme -> SemanticRole -> Int -> Double -> Text
renderColoredBar = renderColoredBarWithCaps defaultCaps

-- | Renders a concise summary for a single unit with dynamic width and default theme.
renderUnitSummaryWithWidth :: Int -> Int -> UnitInfo -> Text
renderUnitSummaryWithWidth = renderUnitSummaryWithWidthThemed rasikaTheme

-- | Renders a concise summary for a single unit with dynamic width and explicit theme.
renderUnitSummaryWithWidthThemed :: Theme -> Int -> Int -> UnitInfo -> Text
renderUnitSummaryWithWidthThemed = renderUnitSummaryWithWidthAndCaps defaultCaps

-- | Renders a concise summary for a single unit with dynamic width, explicit theme, and capabilities.
renderUnitSummaryWithWidthAndCaps :: TerminalCaps -> Theme -> Int -> Int -> UnitInfo -> Text
renderUnitSummaryWithWidthAndCaps caps theme barWidth cols u =
  let totalMods = Map.size (uiModules u)
      doneMods = length (filter isModuleDone (Map.elems (uiModules u)))
      ratio = if totalMods > 0 then fromIntegral doneMods / fromIntegral totalMods else 0.0
      unitRole = case uiStatus u of
        UnitCompleted _ -> RoleStateDone
        UnitBuilding _ -> RoleStateCompiling
        UnitFailed _ _ -> RoleStateFailed
        _ -> RoleStateWaiting
      bar = renderColoredBarWithCaps caps theme unitRole barWidth ratio
      (statusLabel, statusRole) = case uiStatus u of
        UnitPlanned -> ("planned", RoleStateWaiting)
        UnitBuilding _ -> ("building", RoleStateCompiling)
        UnitCompleted c -> ("completed (" <> T.pack (show c) <> ")", RoleStateDone)
        UnitFailed c _ -> ("failed (" <> T.pack (show c) <> ")", RoleStateFailed)
        UnitStopped -> ("stopped", RoleStateSkipped)
      coloredStatus = paintRoleWithCaps caps theme statusRole statusLabel
      pkgName = paintBoldWithCaps caps theme RoleChromeTextStrong (unPackageName (uiPackage u))
      raw =
        "  "
          <> pkgName
          <> " "
          <> bar
          <> " "
          <> T.pack (show doneMods)
          <> "/"
          <> T.pack (show totalMods)
          <> " ["
          <> coloredStatus
          <> "]"
   in truncateToCols cols raw

-- | Renders a concise summary for a single unit within the graph view.
renderUnitSummary :: UnitInfo -> Text
renderUnitSummary = renderUnitSummaryThemed rasikaTheme

-- | Renders a concise summary for a single unit with an explicit theme.
renderUnitSummaryThemed :: Theme -> UnitInfo -> Text
renderUnitSummaryThemed theme = renderUnitSummaryWithWidthThemed theme defaultBarWidth 80

-- | Computes the overall progress bar with customized width and default theme.
renderOverallBarWithWidth :: Int -> BuildModel -> Text
renderOverallBarWithWidth = renderOverallBarWithWidthThemed rasikaTheme

-- | Computes the overall progress bar with customized width and explicit theme.
renderOverallBarWithWidthThemed :: Theme -> Int -> BuildModel -> Text
renderOverallBarWithWidthThemed = renderOverallBarWithWidthAndCaps defaultCaps

-- | Computes the overall progress bar with customized width, explicit theme, and capabilities.
renderOverallBarWithWidthAndCaps :: TerminalCaps -> Theme -> Int -> BuildModel -> Text
renderOverallBarWithWidthAndCaps caps theme barW model =
  let allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
      totalMods = length allMods
      doneMods = length (filter isModuleDone allMods)
      ratio = if totalMods > 0 then fromIntegral doneMods / fromIntegral totalMods else 0.0
      bar = renderColoredBarWithCaps caps theme RoleStateDone barW ratio
   in bar <> " " <> T.pack (show doneMods) <> "/" <> T.pack (show totalMods)

-- | Formats the composite overall progress bar for the footer using default theme.
renderOverallBar :: BuildModel -> Text
renderOverallBar = renderOverallBarThemed rasikaTheme

-- | Formats the composite overall progress bar for the footer with an explicit theme.
renderOverallBarThemed :: Theme -> BuildModel -> Text
renderOverallBarThemed theme model =
  let counts = countModulesByStatus model
      doneCount = Map.findWithDefault 0 "done" counts
      blockedCount = Map.findWithDefault 0 "blocked" counts
      totalMods = sum (Map.elems counts)
   in if themeName theme == "plain"
        then renderSegmentedBar defaultBarWidth doneCount blockedCount totalMods
        else
          let width = defaultBarWidth
              doneCells = if totalMods > 0 then (doneCount * width) `div` totalMods else 0
              blockedCells = if totalMods > 0 then (blockedCount * width) `div` totalMods else 0
              remCells = max 0 (width - doneCells - blockedCells)
              donePart = if doneCells > 0 then paintRole theme RoleStateDone (T.replicate doneCells "█") else ""
              blockedPart = if blockedCells > 0 then paintRole theme RoleStateBlocked (T.replicate blockedCells "░") else ""
              remPart = T.replicate remCells " "
           in "[" <> donePart <> blockedPart <> remPart <> "]"

-- | Word-sized trend sparkline (@▁▂▃▄▅▆▇█@ in UTF-8, @._-=+*#%@ in ASCII; audit §7-3).
-- Returns empty text for empty input; flat values render cleanly without division by zero.
renderSparkline :: GlyphSet -> [Int64] -> Text
renderSparkline _ [] = ""
renderSparkline gs samples@(x0 : _) =
  let levels = case gs of
        GlyphAscii7 -> "._-=+*#%" :: String
        _ -> "▁▂▃▄▅▆▇█"
      maxIdx = length levels - 1
      lo = foldl' min x0 samples
      hi = foldl' max x0 samples
      spanVal = hi - lo
      charAt i = case drop (max 0 (min maxIdx i)) levels of
        (c : _) -> c
        [] -> ' '
      toGlyph v
        | spanVal <= 0 = charAt 0
        | otherwise =
            let scaled = fromIntegral (v - lo) * fromIntegral maxIdx / fromIntegral spanVal :: Double
             in charAt (round scaled)
   in T.pack (map toGlyph samples)

-- | Time-weighted overall progress bar when EVERY module has a positive
-- historical duration; otherwise falls back honestly to module count,
-- always labelling the basis (@by time@ vs @by count@; audit §7-1).
renderWeightedOverallBar ::
  TerminalCaps ->
  Theme ->
  Int ->
  (UnitId -> ModuleName -> Maybe Int64) ->
  BuildModel ->
  Text
renderWeightedOverallBar caps theme barW estimateOf model =
  let mods = [(uiId u, mi) | u <- Map.elems (bmUnits model), mi <- Map.elems (uiModules u)]
      totalMods = length mods
      doneMods = length [() | (_, mi) <- mods, isModuleDone mi]
      mEstimates =
        traverse
          ( \(uid, mi) -> do
              est <- estimateOf uid (miName mi)
              if est > 0 then Just (est, isModuleDone mi) else Nothing
          )
          mods
   in case mEstimates of
        Just ests
          | not (null ests) ->
              let totalW = sum (map fst ests)
                  doneW = sum [w | (w, True) <- ests]
                  ratio = if totalW > 0 then fromIntegral doneW / fromIntegral totalW else 0.0
                  bar = renderColoredBarWithCaps caps theme RoleStateDone barW ratio
               in bar <> " " <> T.pack (show doneMods) <> "/" <> T.pack (show totalMods) <> " (by time)"
        _ ->
          let ratio = if totalMods > 0 then fromIntegral doneMods / fromIntegral totalMods else 0.0
              bar = renderColoredBarWithCaps caps theme RoleStateDone barW ratio
           in bar <> " " <> T.pack (show doneMods) <> "/" <> T.pack (show totalMods) <> " (by count)"

-- | Formats a human-readable duration in milliseconds to seconds / minutes.
formatDurationMs :: Int64 -> Text
formatDurationMs ms
  | ms < 1000 = T.pack (show ms) <> "ms"
  | otherwise =
      let secs = fromIntegral ms / 1000.0 :: Double
          rounded = (fromIntegral (round (secs * 10.0) :: Int) / 10.0) :: Double
       in T.pack (show rounded) <> "s"

-- | Formats a memory allocation in bytes to KB/MB/GB.
formatBytes :: Int64 -> Text
formatBytes b
  | b < 1024 = T.pack (show b) <> " B"
  | b < 1048576 = T.pack (show (b `div` 1024)) <> " KB"
  | otherwise = T.pack (show (b `div` 1048576)) <> " MB"
