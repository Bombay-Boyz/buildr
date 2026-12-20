-- |
-- Module      : Buildr.View
-- Description : Pure view renderers for Graph, Zen, Mosaic, Plain, and Linear modes.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure functions from BuildModel to formatted frames satisfying §11, §12, and §16.
-- Every view is total, stack-safe, and independent of IO effects.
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
  , renderZenView
  , renderZenViewThemed
  , renderZenViewWithCaps
  , renderMosaicView
  , renderMosaicViewThemed
  , renderMosaicViewWithDims
  , renderMosaicViewWithDimsThemed
  , renderMosaicViewWithDimsAndCaps
  , renderPlainView
  , renderPlainViewCi
  , renderLinearView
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
    ( TerminalCaps(..),
      TerminalDimensions(..),
      calculateDynamicBarWidth,
      defaultCaps,
      defaultDimensions,
      effectiveViewMode )
import Buildr.Dashboard
    ( defaultDashboardOptions,
      renderDashboard )
import Buildr.Event
    ( BuildOutcome(..),
      DiagnosticPayload(..),
      DiagnosticSeverity(..),
      ModuleName(..),
      PackageName(..),
      SourceSpan(..),
      spanKnown,
      spanLocation,
      UnitId(..) )
import Buildr.Render.Diagnostic ( formatDiagnostic )
import Buildr.Grammar
    ( asciiFor,
      defaultBarWidth,
      lookupEighth,
      renderBarWithSet,
      renderSegmentedBar,
      stateGlyph,
      stateGlyphForSet,
      stateName,
      GlyphSet(GlyphAscii7, GlyphRichUnicode, GlyphBasicUtf8),
      ViewMode(..),
      VisualState(..) )
import Buildr.Model
    ( bmFinality,
      bmOutcome,
      countModulesByStatus,
      isModuleDone,
      transitiveDependents,
      BuildModel(bmStoreLogs, bmRecentDone, bmLastPhase, bmLocalUnits,
                 bmBusySlots, bmTotalSlots, bmClockNs, bmDiagnostics, bmUnitDeps,
                 bmUnits),
      ModuleInfo(miStatus, miPhases, miUnit, miName, miDependencies),
      ModuleStatus(..),
      UnitInfo(uiPackage, uiStatus, uiId, uiModules),
      UnitStatus(UnitStopped, UnitPlanned, UnitBuilding, UnitCompleted,
                 UnitFailed) )
import Buildr.Terminal.Sanitize ( SanitizePolicy(StripAll), sanitize, unSafeText )
import Buildr.Theme
    ( ColorDepth(..),
      SemanticRole(..),
      Theme(..),
      rasikaTheme,
      renderColorByDepth,
      semanticRoleToAnsi16 )
import Buildr.Width ( truncateToCols, visibleWidth )
import Data.Int ( Int64 )
import Data.List ( maximumBy, partition, sortOn )
import Data.Ord ( comparing )
import Data.Text ( Text )
import qualified Data.Map.Strict as Map
    ( elems,
      empty,
      lookup,
      member,
      null,
      size,
      toList,
      insert,
      insertWith,
      findWithDefault,
      fromList,
      fromListWith )
import qualified Data.Set as Set
    ( foldl', member, empty, fromList, insert, null, size, toList, unions )
import qualified Data.Text as T
    ( pack,
      concat,
      intercalate,
      isSuffixOf,
      justifyRight,
      null,
      replace,
      replicate,
      strip,
      take,
      takeWhile,
      unlines,
      singleton )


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
           Nothing  ->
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
           Nothing  ->
             let esc = semanticRoleToAnsi16 role
             in "\ESC[1m" <> esc <> txt <> "\ESC[0m"

-- | Colors bold text using a semantic role from the theme with default capabilities.
paintBold :: Theme -> SemanticRole -> Text -> Text
paintBold = paintBoldWithCaps defaultCaps

-- | Maps a visual state to its semantic color role.
roleForVisual :: VisualState -> SemanticRole
roleForVisual = \case
  VisDone       -> RoleStateDone
  VisCompiling  -> RoleStateCompiling
  VisOverrun    -> RoleStateOverrun
  VisNoHistory  -> RoleStateWaiting
  VisWaiting    -> RoleStateWaiting
  VisSkipped    -> RoleStateSkipped
  VisFolded     -> RoleChromeAccent
  VisFailed     -> RoleStateFailed
  VisBlocked    -> RoleStateBlocked
  VisNotReached -> RoleStateNotReached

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
                 fractionChar = if remEighth > 0 && fullBlocks < width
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

-- | Formats the default Graph Frontier view with optional keyboard selection cursor (§12.1, §12.6).
renderGraphViewSelected :: Maybe Int -> BuildModel -> Text
renderGraphViewSelected = renderGraphViewSelectedThemed rasikaTheme

-- | Formats Graph Frontier view with a specific theme and keyboard selection.
renderGraphViewSelectedThemed :: Theme -> Maybe Int -> BuildModel -> Text
renderGraphViewSelectedThemed theme = renderGraphViewWithDimsThemed theme defaultDimensions

-- | Formats the Graph Frontier view with dynamic column width scaling and truncation (§19, §20).
renderGraphViewWithDims :: TerminalDimensions -> Maybe Int -> BuildModel -> Text
renderGraphViewWithDims = renderGraphViewWithDimsThemed rasikaTheme

-- | Formats the Graph Frontier view with explicit theme, dynamic scaling, and truncation.
renderGraphViewWithDimsThemed :: Theme -> TerminalDimensions -> Maybe Int -> BuildModel -> Text
renderGraphViewWithDimsThemed = renderGraphViewWithDimsAndCaps defaultCaps

-- | Formats the Graph Frontier view with explicit theme, dynamic scaling, capabilities, and truncation.
renderGraphViewWithDimsAndCaps :: TerminalCaps -> Theme -> TerminalDimensions -> Maybe Int -> BuildModel -> Text
renderGraphViewWithDimsAndCaps caps theme dims mSel model =
  let units = Map.elems (bmUnits model)
      totalUnits = length units
      isActive u = case uiStatus u of
        UnitPlanned -> not (Map.null (uiModules u))
        _           -> True
      (activeUnits, inactiveUnits) = partition isActive units
      foldedGlyph = stateGlyphForSet (tcGlyphSet caps) VisFolded
      foldedLine = if null inactiveUnits
                     then []
                     else [truncateToCols cols ("  " <> paintRoleWithCaps caps theme RoleChromeAccent (foldedGlyph <> " ") <> T.pack (show (length inactiveUnits)) <> " dependencies planned/waiting")]
      footer = truncateToCols cols (paintBoldWithCaps caps theme RoleChromeTextStrong "Overall: " <> renderOverallBarWithWidthAndCaps caps theme dynBarWidth model)
      helpLine = case mSel of
        Just idx -> [truncateToCols cols (paintRoleWithCaps caps theme RoleChromeMutedStrong ("  [Keys: ↑/↓ select (row " <> T.pack (show idx) <> ") | g/m/z view | t warnings | x explain | 1-9 fits | e edit | q detach]"))]
        Nothing  -> [truncateToCols cols (paintRoleWithCaps caps theme RoleChromeMutedStrong "  [Keys: g/m/z view | t warnings | x explain | 1-9 fits | ↑/↓ select | q detach]")]
      nLocal = length [ () | u <- units, Set.member (uiId u) (bmLocalUnits model) ]
      unitsTxt | Set.null (bmLocalUnits model) = T.pack (show totalUnits)
               | otherwise = T.pack (show nLocal) <> " local · " <> T.pack (show (totalUnits - nLocal)) <> " deps"
      headerRaw = "=== buildr: Graph Frontier (Units: " <> unitsTxt
               <> " | Slots: " <> T.pack (show (bmBusySlots model)) <> "/"
               <> T.pack (show (bmTotalSlots model)) <> ") ==="
      header = truncateToCols cols (paintBoldWithCaps caps theme RoleChromeAccent headerRaw)
      whyLines = [ truncateToCols cols l | Just l <- [bottleneckLine caps theme model] ]
      -- VIS-3 height budget: the whole frame fits in rows-1 (paintFrame's limit).
      fixedRows = 1 + length whyLines + length foldedLine + 1 + length helpLine
      unitBudget = max 1 (tdRows dims - 1 - fixedRows)
      blocks0 = map unitBlock activeUnits
      -- the selection cursor (↑/↓) walks the module rows actually shown
      shownKeys = concat [ map (\m -> (uiId u, miName m)) (p <> r) | (u, p, r, _) <- blocks0 ]
      selKey = case mSel of
        Just i | i >= 0, (k : _) <- drop i shownKeys -> Just k
        _                                          -> Nothing
      unitLines
        | null activeUnits = map (renderUnitSummaryWithWidthAndCaps caps theme dynBarWidth cols) (take unitBudget units)
        | otherwise        = fitBlocks selKey unitBudget blocks0
  in T.unlines
       ( [header]
       <> unitLines
       <> whyLines
       <> foldedLine
       <> [footer]
       <> helpLine
       )
  where
    cols = tdCols dims
    dynBarWidth = calculateDynamicBarWidth cols

    -- One unit: its summary line, the modules that must stay visible
    -- (compiling, failed, blocked), the three most recently finished, and one
    -- folded line counting everything else.
    unitBlock u =
      let mods = Map.elems (uiModules u)
          pinned = sortOn pinOrder [ m | m <- mods, isPinned (miStatus m) ]
          recentKeys = [ mn | (uid, mn) <- bmRecentDone model, uid == uiId u ]
          recent = [ m | k <- recentKeys, Just m <- [Map.lookup k (uiModules u)], isModuleDone m ]
          shownSet = Set.fromList (map miName (pinned <> recent))
          rest = [ m | m <- mods, not (Set.member (miName m) shownSet) ]
          count p = length (filter (p . miStatus) rest)
          parts = [ T.pack (show n) <> " " <> lbl
                  | (n, lbl) <- [ (count isDoneSt, "done"), (count (== ModPending), "waiting")
                                , (count isSkippedSt, "skipped"), (count (== ModNotReached), "not reached") ]
                  , n > 0 ]
      in (u, pinned, recent, parts)

    renderFoldRow parts =
      truncateToCols cols ("    " <> paintRoleWithCaps caps theme RoleChromeMuted
        (stateGlyphForSet (tcGlyphSet caps) VisFolded <> " " <> T.intercalate " · " parts))

    fitBlocks selKey budget bs =
      let foldCount parts = if null parts then 0 else 1
          fullCount = sum [ 1 + length p + length r + foldCount parts | (_, p, r, parts) <- bs ]
          noRecCount = sum [ 1 + length p + foldCount parts | (_, p, _, parts) <- bs ]
          renderHeader u = renderUnitSummaryWithWidthAndCaps caps theme dynBarWidth cols u
          noRecThunks =
            concat
              [ [renderHeader u]
                <> [ moduleRow selKey m | m <- p ]
                <> [ renderFoldRow parts | not (null parts) ]
              | (u, p, _, parts) <- bs ]
      in if fullCount <= budget
           then concat
                  [ [renderHeader u]
                    <> [ moduleRow selKey m | m <- p ]
                    <> [ moduleRow selKey m | m <- r ]
                    <> [ renderFoldRow parts | not (null parts) ]
                  | (u, p, r, parts) <- bs ]
         else if noRecCount <= budget
           then noRecThunks
         else let keep = max 0 (budget - 1)
              in take keep noRecThunks
                 <> [ truncateToCols cols (paintRoleWithCaps caps theme RoleChromeMuted
                        ("  … " <> T.pack (show (noRecCount - keep)) <> " more rows (window too short)")) ]

    isPinned st = case st of
      ModCompiling _ -> True
      ModFailed _    -> True
      ModBlocked _   -> True
      _              -> False
    pinOrder m = case miStatus m of
      ModFailed _    -> (0 :: Int, 0)
      ModCompiling t -> (1, t)
      _              -> (2, 0)
    isDoneSt st = case st of ModDone _ _ -> True; _ -> False
    isSkippedSt st = case st of ModSkipped _ -> True; _ -> False

    moduleRow selKey m =
      let vState = statusToVisual (miStatus m)
          glyph = stateGlyphForSet (tcGlyphSet caps) vState
          vRole = roleForVisual vState
          coloredGlyph = paintBoldWithCaps caps theme vRole glyph
          modRatio = case miStatus m of
            ModDone _ _ -> 1.0
            ModCompiling _ -> 0.5
            _ -> 0.0
          modBar = renderColoredBarWithCaps caps theme vRole (max 6 (dynBarWidth `div` 2)) modRatio
          infoStr = case miStatus m of
            ModDone ms alloc -> paintRoleWithCaps caps theme RoleChromeMuted (formatDurationMs ms <> " (" <> formatBytes alloc <> ")")
            ModCompiling started ->
              -- GHC reports a phase when it ends, so this is the last finished phase
              let lastP = case Map.lookup (miUnit m, miName m) (bmLastPhase model) of
                    Just p  -> " (last: " <> p <> ")"
                    Nothing -> ""
                  el = elapsedMs started
              in paintRoleWithCaps caps theme RoleStateCompiling ("compiling " <> formatDurationMs el <> lastP)
            ModSkipped reas -> paintRoleWithCaps caps theme RoleStateSkipped reas
            ModFailed errs -> paintBoldWithCaps caps theme RoleStateFailed ("failed (" <> T.pack (show errs) <> " errors)")
            ModBlocked blk -> paintRoleWithCaps caps theme RoleStateBlocked ("blocked by " <> unModuleName blk)
            _ -> paintRoleWithCaps caps theme vRole (stateName vState)
          cursor = if selKey == Just (miUnit m, miName m) then paintBoldWithCaps caps theme RoleChromeAccent "▶ " else "  "
          rowRaw = cursor <> "  " <> coloredGlyph <> " " <> paintRoleWithCaps caps theme RoleChromeText (unModuleName (miName m)) <> " " <> modBar <> " " <> infoStr
      in truncateToCols cols rowRaw

    elapsedMs started = max 0 ((bmClockNs model - started) `div` 1000000)

-- | "Why is it waiting" (report §6.3 A): among modules compiling now, the one
-- the most unfinished modules of its unit transitively depend on, how long it
-- has been compiling (as of the latest event), and how many wait on it.
-- Nothing is shown when nothing is compiling. Counts come only from the
-- observed module graph; nothing is estimated.
bottleneckLine :: TerminalCaps -> Theme -> BuildModel -> Maybe Text
bottleneckLine caps theme model =
  let cands = concatMap unitCandidates (Map.elems (bmUnits model))
  in case cands of
       [] -> Nothing
       _  ->
         let (n, m) = maximumBy (comparing (\(k, x) -> (k, negate (startOf x)))) cands
             el = case miStatus m of
               ModCompiling t -> formatDurationMs (max 0 ((bmClockNs model - t) `div` 1000000))
               _              -> ""
             what | n == 0    = "nothing is waiting on it"
                  | n == 1    = "1 module waits on it"
                  | otherwise = T.pack (show n) <> " modules wait on it"
         in Just ("  " <> paintBoldWithCaps caps theme RoleStateCompiling "Bottleneck: "
                  <> paintBoldWithCaps caps theme RoleChromeTextStrong (unModuleName (miName m))
                  <> paintRoleWithCaps caps theme RoleChromeMuted (" compiling " <> el <> " · " <> what))
  where
    startOf x = case miStatus x of ModCompiling t -> t; _ -> 0
    unitCandidates u =
      let mods = Map.elems (uiModules u)
          compiling = [ m | m <- mods, ModCompiling _ <- [miStatus m] ]
      in case compiling of
           [] -> []
           _  ->
             let unfinished = [ x | x <- mods, not (isModuleDone x) ]
                 revDeps = foldl' (\acc x ->
                   let nm = miName x
                   in Set.foldl' (\a dep -> Map.insertWith (++) dep [nm] a) acc (miDependencies x))
                   Map.empty unfinished
             in if Map.null revDeps
                  then [ (0, m) | m <- compiling ]
                  else [ (waitingOn revDeps (miName m), m) | m <- compiling ]
    -- unfinished modules in the same unit that depend on start, directly or not
    waitingOn revDeps start = go Set.empty [start]
      where
        go seen [] = Set.size seen
        go seen (t : ts) =
          let new = [ y | y <- Map.findWithDefault [] t revDeps, y /= start, not (Set.member y seen) ]
          in go (foldr Set.insert seen new) (new <> ts)

-- | Formats the default Graph Frontier view (§12.1).
renderGraphView :: BuildModel -> Text
renderGraphView = renderGraphViewThemed rasikaTheme

-- | Formats Graph Frontier view with an explicit theme.
renderGraphViewThemed :: Theme -> BuildModel -> Text
renderGraphViewThemed theme = renderGraphViewSelectedThemed theme Nothing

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
        UnitBuilding _  -> RoleStateCompiling
        UnitFailed _ _  -> RoleStateFailed
        _               -> RoleStateWaiting
      bar = renderColoredBarWithCaps caps theme unitRole barWidth ratio
      (statusLabel, statusRole) = case uiStatus u of
        UnitPlanned       -> ("planned", RoleStateWaiting)
        UnitBuilding _    -> ("building", RoleStateCompiling)
        UnitCompleted c   -> ("completed (" <> T.pack (show c) <> ")", RoleStateDone)
        UnitFailed c _    -> ("failed (" <> T.pack (show c) <> ")", RoleStateFailed)
        UnitStopped       -> ("stopped", RoleStateSkipped)
      coloredStatus = paintRoleWithCaps caps theme statusRole statusLabel
      pkgName = paintBoldWithCaps caps theme RoleChromeTextStrong (unPackageName (uiPackage u))
      raw = "  " <> pkgName <> " " <> bar <> " "
         <> T.pack (show doneMods) <> "/" <> T.pack (show totalMods) <> " [" <> coloredStatus <> "]"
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

-- | Renders the single-line Zen view with default theme (§12.2).
renderZenView :: BuildModel -> Text
renderZenView = renderZenViewThemed rasikaTheme

-- | Renders the single-line Zen view with explicit theme (§12.2).
renderZenViewThemed :: Theme -> BuildModel -> Text
renderZenViewThemed = renderZenViewWithCaps defaultCaps

-- | Renders the single-line Zen view with explicit theme and capabilities (§12.2).
renderZenViewWithCaps :: TerminalCaps -> Theme -> BuildModel -> Text
renderZenViewWithCaps caps theme model =
  let counts = countModulesByStatus model
      doneCount = Map.findWithDefault 0 "done" counts
      failedCount = Map.findWithDefault 0 "failed" counts
      totalMods = sum (Map.elems counts)
      ratio = if totalMods > 0 then fromIntegral doneCount / fromIntegral totalMods else 0.0
      barRole = if failedCount > 0
                  then RoleStateFailed
                  else if doneCount == totalMods && totalMods > 0
                         then RoleStateDone
                         else RoleStateCompiling
      bar = renderColoredBarWithCaps caps theme barRole defaultBarWidth ratio
      failMarker = stateGlyphForSet (tcGlyphSet caps) VisFailed
      statusStr = if failedCount > 0
                    then paintBoldWithCaps caps theme RoleStateFailed (failMarker <> " " <> T.pack (show failedCount) <> " failed")
                    else if doneCount == totalMods && totalMods > 0
                           then paintBoldWithCaps caps theme RoleStateDone "completed"
                           else paintBoldWithCaps caps theme RoleStateCompiling "compiling"
      logo = paintBoldWithCaps caps theme RoleChromeAccent "buildr"
      -- compact mode (pending B3): what is compiling now, and the counts that matter
      compiling = sortOn (\(t, _) -> negate t)
                    [ (t, mi) | u <- Map.elems (bmUnits model), mi <- Map.elems (uiModules u), ModCompiling t <- [miStatus mi] ]
      nowPart = case compiling of
        [] -> ""
        ((t, mi) : more) ->
          " · " <> paintRoleWithCaps caps theme RoleStateCompiling
                     (stateGlyphForSet (tcGlyphSet caps) VisCompiling <> " " <> unModuleName (miName mi) <> " "
                      <> formatDurationMs (max 0 ((bmClockNs model - t) `div` 1000000)))
                <> (if null more then "" else paintRoleWithCaps caps theme RoleChromeMuted (" +" <> T.pack (show (length more))))
      nWarn = length [ () | d <- bmDiagnostics model, diagSeverity d == SeverityWarning ]
      nErr  = length [ () | d <- bmDiagnostics model, diagSeverity d == SeverityError ]
      diagPart = (if nErr > 0 then " · " <> paintBoldWithCaps caps theme RoleStateFailed (T.pack (show nErr) <> (if nErr == 1 then " error" else " errors")) else "")
              <> (if nWarn > 0 then " · " <> paintRoleWithCaps caps theme RoleStateOverrun (T.pack (show nWarn) <> (if nWarn == 1 then " warning" else " warnings")) else "")
  in logo <> " " <> bar <> " " <> T.pack (show doneCount) <> "/" <> T.pack (show totalMods) <> " · " <> statusStr <> nowPart <> diagPart

-- | Renders the Mosaic view adapted to dynamic terminal dimensions (§12.3, §19, §20).
renderMosaicViewWithDims :: TerminalDimensions -> BuildModel -> Text
renderMosaicViewWithDims = renderMosaicViewWithDimsThemed rasikaTheme

-- | Renders the Mosaic view adapted to dynamic terminal dimensions and explicit theme (§12.3, §17).
renderMosaicViewWithDimsThemed :: Theme -> TerminalDimensions -> BuildModel -> Text
renderMosaicViewWithDimsThemed = renderMosaicViewWithDimsAndCaps defaultCaps

-- | Renders the Mosaic view chunked by rendered terminal cell width so
-- multi-char ASCII glyphs like @[O]@ never overflow @tdCols@ (audit F-17).
renderMosaicViewWithDimsAndCaps :: TerminalCaps -> Theme -> TerminalDimensions -> BuildModel -> Text
renderMosaicViewWithDimsAndCaps caps theme dims model =
  let allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
      cellForMod m =
        let vState = statusToVisual (miStatus m)
            ch = asciiFor (tcGlyphSet caps) (stateGlyphForSet (tcGlyphSet caps) vState)
            role = roleForVisual vState
        in (paintRoleWithCaps caps theme role ch, visibleWidth ch)
      cells = map cellForMod allMods
      maxRowWidth = max 3 (tdCols dims - 6)
      chunkedLines = map (T.concat . map fst) (chunkByWidth maxRowWidth cells)
      header = paintBoldWithCaps caps theme RoleChromeAccent "buildr mosaic:"
  in if null chunkedLines
       then header <> " []"
       else T.unlines (header : map (\l -> "  [" <> l <> "]") chunkedLines)
  where
    chunkByWidth _ [] = []
    chunkByWidth limit xs = go limit [] 0 xs
      where
        go _ [] _ [] = []
        go _ acc _ [] = [reverse acc]
        go lim acc curW (item@(_, w) : rest)
          | not (null acc) && curW + w > lim = reverse acc : go lim [item] w rest
          | otherwise                        = go lim (item : acc) (curW + w) rest

-- | Renders the Mosaic view with default terminal dimensions (§12.3).
renderMosaicView :: BuildModel -> Text
renderMosaicView = renderMosaicViewWithDims defaultDimensions

-- | Renders the Mosaic view with explicit theme and default terminal dimensions.
renderMosaicViewThemed :: Theme -> BuildModel -> Text
renderMosaicViewThemed theme = renderMosaicViewWithDimsThemed theme defaultDimensions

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
             blockedPart = if blockedCells > 0 then paintRole theme RoleStateBlocked (T.replicate blockedCells "╳") else ""
             remPart = T.replicate remCells " "
         in "[" <> donePart <> blockedPart <> remPart <> "]"



-- | Renders the Plain / CI view suitable for non-interactive log files (§12.4).
renderPlainView :: BuildModel -> Text
renderPlainView = renderPlainViewWithSet GlyphRichUnicode

-- | Renders the Plain / CI view using the active terminal glyph set so
-- non-UTF-8 terminals show ASCII state markers instead of @?@.
renderPlainViewWithSet :: GlyphSet -> BuildModel -> Text
renderPlainViewWithSet gs model =
  let units = Map.elems (bmUnits model)
      renderUnitPlain u =
        let san = unSafeText . sanitize StripAll
            mods = Map.elems (uiModules u)
            modLines = map (\m -> "  " <> stateGlyphForSet gs (statusToVisual (miStatus m))
                                    <> " " <> san (unModuleName (miName m)) <> " ("
                                    <> stateName (statusToVisual (miStatus m)) <> ")") mods
        in "Unit " <> san (unUnitId (uiId u)) <> ":\n" <> T.unlines modLines
      diags = bmDiagnostics model
      diagSection = if null diags
                      then ""
                      else "\n--- Diagnostics ---\n" <> T.concat (map formatDiagnostic (reverse diags))
  in T.concat (map renderUnitPlain units) <> diagSection

-- | Renders the Plain view tailored for GitHub Actions with collapsible groups and annotations (§19).
renderPlainViewCi :: BuildModel -> Text
renderPlainViewCi model =
  let sanLine = T.replace "\n" " " . unSafeText . sanitize StripAll
      units = Map.elems (bmUnits model)
      renderUnitCi u =
        let mods = Map.elems (uiModules u)
            modLines = map (\m -> "  " <> T.singleton (stateGlyph (statusToVisual (miStatus m)))
                                    <> " " <> sanLine (unModuleName (miName m)) <> " ("
                                    <> stateName (statusToVisual (miStatus m)) <> ")") mods
        in "::group::Unit " <> sanLine (unPackageName (uiPackage u)) <> " (" <> sanLine (unUnitId (uiId u)) <> ")\n"
             <> T.unlines modLines
             <> "::endgroup::\n"
      diags = bmDiagnostics model
      renderDiagCi d =
        let sp = diagSpan d
            file = sanLine (T.pack (spanFile sp))
            line = spanStartLine sp
            col = spanStartCol sp
            cmd = if diagSeverity d == SeverityError then "::error " else "::warning "
            -- GitHub accepts an annotation without a location; never invent one
            loc = if spanKnown sp
                    then "file=" <> file <> ",line=" <> T.pack (show line) <> ",col=" <> T.pack (show col) <> "::"
                    else "::"
            msg = sanLine (T.intercalate " " (diagMessage d))
        in cmd <> loc <> msg <> "\n"
      diagSection = if null diags
                      then ""
                      else T.concat (map renderDiagCi (reverse diags))
  in T.concat (map renderUnitCi units) <> diagSection

-- | Renders the Linear accessible view designed for screen readers (§12.5).
renderLinearView :: BuildModel -> Text
renderLinearView model =
  let counts = countModulesByStatus model
      doneCount = Map.findWithDefault 0 "done" counts
      totalMods = sum (Map.elems counts)
      pct = if totalMods > 0 then (doneCount * 100) `div` totalMods else 0
  in "Build progress is at " <> T.pack (show pct) <> " percent. "
       <> T.pack (show doneCount) <> " of " <> T.pack (show totalMods) <> " modules compiled."

-- | Maps domain module status to the visual state grammar.
statusToVisual :: ModuleStatus -> VisualState
statusToVisual = \case
  ModPending     -> VisWaiting
  ModCompiling _ -> VisCompiling
  ModDone _ _    -> VisDone
  ModSkipped _   -> VisSkipped
  ModFailed _    -> VisFailed
  ModBlocked _   -> VisBlocked
  ModNotReached  -> VisNotReached

-- | Finds the module with the highest memory allocation, returning its name, allocation, and dominant phase.
computeHeaviestModule :: BuildModel -> Maybe (Text, Int64, Text)
computeHeaviestModule model =
  let allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
      doneMods = [ m | m <- allMods, isModuleDone m ]
      extractAlloc m =
        let phases = Map.toList (miPhases m)
            totalAlloc = case miStatus m of ModDone _ a -> a; _ -> 0
            domPhase = if null phases
                         then "compile"
                         else fst (maximumBy (comparing (snd . snd)) phases)
        in (unModuleName (miName m), totalAlloc, domPhase)
  in if null doneMods
       then Nothing
       else Just (maximumBy (comparing (\(_, a, _) -> a)) (map extractAlloc doneMods))

-- | Finds the module that took the longest time to compile.
computeSlowestModule :: BuildModel -> Maybe (Text, Int64)
computeSlowestModule model =
  let allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
      doneDurations = [ (unModuleName (miName m), d) | m <- allMods, ModDone d _ <- [miStatus m] ]
  in if null doneDurations
       then Nothing
       else Just (maximumBy (comparing snd) doneDurations)

-- | A no-op build (vision B3): it succeeded, GHC compiled no module, and
-- there was no diagnostic. Then the full summary has nothing to say and a
-- single line is printed instead (unless @--summary@ is given).
isNoOpBuild :: BuildModel -> Bool
isNoOpBuild m =
  bmOutcome m == Just BuildSuccess
    && null (bmDiagnostics m)
    && all (\mi -> miStatus mi == ModPending) [ mi | u <- Map.elems (bmUnits m), mi <- Map.elems (uiModules u) ]

-- | @buildr: up to date · 40 modules · 0.05s@, plus @· was failing@ when
-- the previous build of this project failed. The module count is the number
-- of local modules buildr knows; it is left out when no module graph exists.
renderNoOpLine :: TerminalCaps -> Bool -> BuildModel -> Int64 -> Text
renderNoOpLine caps prevFailed m wallNs =
  let nMods = length [ () | u <- Map.elems (bmUnits m), mi <- Map.elems (uiModules u), const True mi ]
      parts = ["buildr: up to date"]
           <> [ T.pack (show nMods) <> (if nMods == 1 then " module" else " modules") | nMods > 0 ]
           <> [ formatDurationMs (max 0 (wallNs `div` 1000000)) ]
           <> [ "was failing" | prevFailed ]
  in asciiFor (tcGlyphSet caps) (T.intercalate " · " parts) <> "\n"

-- | Grouped view of the build's diagnostics (report §6.3 B). Errors are
-- grouped by file with their GHC codes and how many modules each file's
-- module blocks, so the root cause stands out from the cascade; the first
-- error GHC reported is named as the place to start. Warnings are grouped by
-- code. The raw GHC text is not replaced: it is printed above the summary
-- and kept in the recorded trace.
diagnosticDigest :: BuildModel -> [Text]
diagnosticDigest model =
  let diags = reverse (bmDiagnostics model)              -- arrival order
      errs  = [ d | d <- diags, diagSeverity d == SeverityError ]
      warns = [ d | d <- diags, diagSeverity d == SeverityWarning ]
      file d = if null (spanFile (diagSpan d)) then "(no source location)" else T.pack (spanFile (diagSpan d))
      code d = maybe "no code" (\c -> "GHC-" <> T.justifyRight 5 '0' (T.pack (show c))) (diagCode d)
      firstLine d = case diagMessage d of
        (l : _) -> T.strip (T.takeWhile (/= '\n') (T.strip l))
        []      -> ""
      tally xs = Map.toList (Map.fromListWith (+) [ (x, 1 :: Int) | x <- xs ])
      codes ds = T.intercalate ", " [ c <> (if n > 1 then " ×" <> T.pack (show n) else "") | (c, n) <- tally (map code ds) ]
      mods = [ mi | u <- Map.elems (bmUnits model), mi <- Map.elems (uiModules u) ]
      moduleOf f = [ miName mi | mi <- mods
                   , let stem = T.replace "." "/" (unModuleName (miName mi))
                   , any (`T.isSuffixOf` f) [stem <> ".hs", stem <> ".lhs", stem <> ".hs-boot"] ]
      -- everything downstream of the failing module that did not finish
      -- (directly blocked and transitively not reached)
      blockedBy mn =
        let unfinished = [ mi | mi <- mods, not (isModuleDone mi), miName mi /= mn ]
            go seen [] = seen
            go seen (t : ts) =
              let new = [ miName x | x <- unfinished, t `Set.member` miDependencies x, not (Set.member (miName x) seen) ]
              in go (foldr Set.insert seen new) (new <> ts)
        in Set.size (go Set.empty [mn])
      byFile = Map.toList (Map.fromListWith (flip (<>)) [ (file d, [d]) | d <- errs ])
      -- other packages left unbuilt because the unit owning this file failed
      unitOf f = [ miUnit mi | mi <- mods
                 , let stem = T.replace "." "/" (unModuleName (miName mi))
                 , any (`T.isSuffixOf` f) [stem <> ".hs", stem <> ".lhs", stem <> ".hs-boot"] ]
      downstream f =
        let us = Set.unions [ transitiveDependents (bmUnitDeps model) uid | uid <- unitOf f ]
            hit = [ u | u <- Map.elems (bmUnits model), Set.member (uiId u) us, uiStatus u == UnitStopped ]
        in (length hit, sum [ length [ () | mi <- Map.elems (uiModules u), miStatus mi == ModNotReached ] | u <- hit ])
      plural n one many = T.pack (show n) <> " " <> (if n == 1 then one else many)
      fileLine (f, ds) =
        let blocks = sum (map blockedBy (moduleOf f))
            (nPk, nMods) = downstream f
            parts = [ plural blocks "module" "modules" <> (if nPk > 0 then " here" else "") | blocks > 0 ]
                 <> [ plural nMods "module" "modules" <> " in " <> plural nPk (if blocks > 0 then "other package" else "package") (if blocks > 0 then "other packages" else "packages") | nPk > 0 ]
        in "  " <> f <> "  " <> T.pack (show (length ds)) <> (if length ds == 1 then " error" else " errors")
           <> " (" <> codes ds <> ")"
           <> (if null parts then "" else " → blocks " <> T.intercalate " and " parts)
      sp d = spanLocation (diagSpan d)
      warnByCode = [ "  " <> c <> flagOf c <> "  ×" <> T.pack (show n) | (c, n) <- tally (map code warns) ]
      flagOf c = case [ f | d <- warns, code d == c, Just f <- [diagFlag d] ] of
        (f : _) -> " (" <> f <> ")"
        []      -> ""
      errorBlock = case errs of
        [] -> []
        (e1 : _) ->
          [ "Errors: " <> T.pack (show (length errs)) <> " in " <> T.pack (show (length byFile))
              <> (if length byFile == 1 then " file" else " files") ]
          <> map fileLine byFile
          <> [ "  Fix first: " <> sp e1 <> " [" <> code e1 <> "] " <> T.take 100 (firstLine e1) ]
      warnBlock = case warns of
        [] -> []
        _  -> ("Warnings: " <> T.pack (show (length warns))) : take 8 warnByCode
  in errorBlock <> warnBlock

-- | The weighted critical path: the dependency chain with the largest total
-- of /measured/ compile time, root first (§10.4, report §6.3 A).
--
-- Weights are only what GHC reported: a module that was not compiled in this
-- build (up to date, blocked, not reached) contributes 0 ms. There is no
-- estimate (previously 1000 ms per unfinished module, which invented time).
--
-- Longest path in a DAG by dynamic programming over a topological order:
-- O(V + E). Nodes are (unit, module), so equally named modules in different
-- units do not merge. Edges that close a cycle (malformed graphs) are ignored.
-- The previous implementation enumerated every path and took 12 s on a
-- 40-module project.
computeWeightedCriticalPath :: BuildModel -> ([Text], Int64)
computeWeightedCriticalPath model =
  let nodes = [ ((uiId u, miName m), m) | u <- Map.elems (bmUnits model), m <- Map.elems (uiModules u) ]
      nodeMap = Map.fromList nodes
      weight m = case miStatus m of
        ModDone ms _ -> max 0 ms
        _            -> 0
      depsOf (uid, _) m = [ k | d <- Set.toList (miDependencies m), let k = (uid, d), Map.member k nodeMap ]
      -- Kahn's algorithm; leftovers (cycles) are appended in key order.
      indeg0 = Map.fromList [ (k, length (depsOf k m)) | (k, m) <- nodes ]
      dependents = Map.fromListWith (++) [ (d, [k]) | (k, m) <- nodes, d <- depsOf k m ]
      kahn [] _ acc = reverse acc
      kahn (k : q) deg acc =
        let ds = Map.findWithDefault [] k dependents
            (deg', ready) = foldl' (\(dm, r) d -> let n = Map.findWithDefault 1 d dm - 1
                                                  in (Map.insert d n dm, if n == 0 then d : r else r)) (deg, []) ds
        in kahn (q ++ reverse ready) deg' (k : acc)
      ordered0 = kahn [ k | (k, n) <- Map.toList indeg0, n == 0 ] indeg0 []
      placed = Set.fromList ordered0
      ordered = ordered0 ++ [ k | (k, _) <- nodes, not (Set.member k placed) ]
      -- best.(k) = (total ms of the heaviest chain ending at k, predecessor on it)
      step acc k = case Map.lookup k nodeMap of
        Nothing -> acc
        Just m ->
          let cands = [ (t, Just d) | d <- depsOf k m, Just (t, _) <- [Map.lookup d acc] ]
              (pre, from) = case cands of
                [] -> (0, Nothing)
                _  -> maximumBy (comparing fst) cands
          in Map.insert k (pre + weight m, from) acc
      best = foldl' step Map.empty ordered
      walk k acc = case Map.lookup k best of
        Just (_, Just p) -> walk p (k : acc)
        _                -> k : acc
  in case Map.toList best of
       [] -> ([], 0)
       xs -> let (endK, (total, _)) = maximumBy (comparing (fst . snd)) xs
             in (map (unModuleName . snd) (walk endK []), total)

-- | Approximates the critical path (longest chain by module count and dependencies).
computeCriticalPath :: BuildModel -> [Text]
computeCriticalPath model = fst (computeWeightedCriticalPath model)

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

-- | Canonical Summary Block specified in §16 using default Rasika theme.
-- Always printed at the end of a build run in all views except Zen.
renderSummaryBlock :: BuildModel -> Int64 -> Text
renderSummaryBlock = renderSummaryBlockThemed rasikaTheme

-- | Canonical Summary Block specified in §16 with an explicit theme.
renderSummaryBlockThemed :: Theme -> BuildModel -> Int64 -> Text
renderSummaryBlockThemed = renderSummaryBlockWithCaps defaultCaps

-- | Canonical Summary Block specified in §16 with an explicit theme and capabilities.
renderSummaryBlockWithCaps :: TerminalCaps -> Theme -> BuildModel -> Int64 -> Text
renderSummaryBlockWithCaps caps theme model wallTimeNs = asciiFor (tcGlyphSet caps) $
  let wallMs = wallTimeNs `div` 1000000
      counts = countModulesByStatus model
      doneCount    = Map.findWithDefault 0 "done" counts
      skippedCount = Map.findWithDefault 0 "skipped" counts
      failedCount  = Map.findWithDefault 0 "failed" counts
      blockedCount = Map.findWithDefault 0 "blocked" counts
      notReached   = Map.findWithDefault 0 "not_reached" counts

      outcomeLabel = case bmOutcome model of
        Just BuildSuccess   -> "SUCCESS"
        Just BuildFailed    -> "FAILED"
        Just BuildCancelled -> "CANCELLED"
        Nothing -> if failedCount > 0 then "FAILED" else "SUCCESS"

      outcomeRole = case bmOutcome model of
        Just BuildSuccess   -> RoleStateDone
        Just BuildFailed    -> RoleStateFailed
        Just BuildCancelled -> RoleStateOverrun
        Nothing -> if failedCount > 0 then RoleStateFailed else RoleStateDone

      styledOutcome = paintBoldWithCaps caps theme outcomeRole outcomeLabel

      countsLine = "Modules: " <> T.pack (show doneCount) <> " done, "
                              <> T.pack (show skippedCount) <> " skipped, "
                              <> T.pack (show failedCount) <> " failed, "
                              <> T.pack (show blockedCount) <> " blocked, "
                              <> T.pack (show notReached) <> " not reached"

      heaviestInfo = case computeHeaviestModule model of
        Just (name, alloc, phase) ->
          "Heaviest module: " <> name <> " (" <> formatBytes alloc <> " in " <> phase <> ")"
        Nothing -> "Heaviest module: none recorded"

      slowestInfo = case computeSlowestModule model of
        Just (name, dur) ->
          "Slowest module:  " <> name <> " (" <> formatDurationMs dur <> ")"
        Nothing -> "Slowest module:  none recorded"

      (critPath, critDur) = computeWeightedCriticalPath model
      critPathLine = if null critPath || critDur <= 0   -- nothing measured: no line
                       then ""
                       else "Critical path:   " <> T.intercalate " -> " (take 6 critPath)
                            <> (if length critPath > 6 then " -> ..." else "")
                            <> " [" <> formatDurationMs critDur <> "]"

      -- cabal targets are package names; a unit id is not a valid target
      failedUnits = [ uiPackage u | u <- Map.elems (bmUnits model), any isModFailed (Map.elems (uiModules u)) ]
      nubOrdText = Set.toList . Set.fromList
      isModFailed m = case miStatus m of
        ModFailed _ -> True
        _           -> False

      nextStep = case bmOutcome model of
        Just BuildCancelled ->
          "Build was cancelled before completion."
        Just BuildFailed ->
          if not (null failedUnits)
            then "Next steps: Run 'buildr build " <> T.intercalate " " (take 3 (nubOrdText (map unPackageName failedUnits))) <> " --keep-going' to rebuild failed targets."
            else "Next steps: Run 'buildr build --keep-going' or check compiler diagnostics above."
        _ ->
          if failedCount > 0
            then if not (null failedUnits)
                   then "Next steps: Run 'buildr build " <> T.intercalate " " (take 3 (nubOrdText (map unPackageName failedUnits))) <> " --keep-going' to rebuild failed targets."
                   else "Next steps: Run 'buildr build --keep-going' or check compiler diagnostics above."
            else "Build completed cleanly."

      storeLogSections =
        let formatStoreLog (pkg, (path, logLines)) =
              let hdr = "--- Cabal Store Failure Log: " <> unUnitId pkg <> " (" <> T.pack path <> ") [last " <> T.pack (show (length logLines)) <> " lines] ---"
                  body = if null logLines
                           then "  See log file above for compilation failure details."
                           else T.unlines logLines
              in hdr <> "\n" <> body
        in case Map.toList (bmStoreLogs model) of
             []   -> []
             logs -> [ "--------------------------------------------------------------------------------"
                     , T.intercalate "\n" (map formatStoreLog logs)
                     ]
  in T.unlines (
       [ "================================================================================"
       , "=== buildr Outcome: " <> styledOutcome <> " (Wall time: " <> formatDurationMs wallMs <> ") ==="
       , "================================================================================"
       , countsLine
       , heaviestInfo
       , slowestInfo
       ]
       <> [ critPathLine | not (T.null critPathLine) ]
       <> diagnosticDigest model
       <> [ nextStep ]
       <> storeLogSections
       <> [ "================================================================================" ]
       )
