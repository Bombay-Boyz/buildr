-- |
-- Module      : Buildr.View.Graph
-- Description : Graph Frontier view renderer (§12.1).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.View.Graph
  ( renderGraphView
  , renderGraphViewThemed
  , renderGraphViewSelected
  , renderGraphViewSelectedThemed
  , renderGraphViewWithDims
  , renderGraphViewWithDimsThemed
  , renderGraphViewWithDimsAndCaps
  , renderGraphViewWithHistory
  ) where

import Buildr.Caps
  ( TerminalCaps (tcGlyphSet)
  , TerminalDimensions (tdCols, tdRows)
  , calculateDynamicBarWidth
  , defaultCaps
  , defaultDimensions
  )
import Buildr.Event (ModuleName (..), UnitId)
import Buildr.Grammar (VisualState (VisFolded), stateGlyphForSet, stateName)
import Buildr.Model
  ( BuildModel (bmBusySlots, bmClockNs, bmLastPhase, bmLocalUnits, bmRecentDone, bmTotalSlots, bmUnits)
  , ModuleInfo (miDependencies, miName, miStatus, miUnit)
  , ModuleStatus (..)
  , UnitInfo (uiId, uiModules, uiStatus)
  , UnitStatus (UnitPlanned)
  , isModuleDone
  )
import Buildr.Theme (SemanticRole (..), Theme, rasikaTheme)
import Buildr.View.Common
  ( formatBytes
  , formatDurationMs
  , paintBoldWithCaps
  , paintRoleWithCaps
  , renderColoredBarWithCaps
  , renderUnitSummaryWithWidthAndCaps
  , renderWeightedOverallBar
  , roleForVisual
  , statusToVisual
  )
import Buildr.Width (truncateToCols)
import Data.Int (Int64)
import Data.List (maximumBy, partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map (elems, empty, findWithDefault, insertWith, lookup, null)
import Data.Ord (comparing)
import Data.Set qualified as Set (empty, foldl', fromList, insert, member, null, size)
import Data.Text (Text)
import Data.Text qualified as T (intercalate, pack, unlines)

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
renderGraphViewWithDimsAndCaps caps theme dims = renderGraphViewWithHistory caps theme dims Map.empty

-- | Formats the Graph Frontier view using an optional map of historical module
-- durations so the overall progress bar is weighted by expected time when every
-- module has history, falling back honestly to @(by count)@ otherwise (audit §7-1).
renderGraphViewWithHistory ::
  TerminalCaps ->
  Theme ->
  TerminalDimensions ->
  Map (UnitId, ModuleName) Int64 ->
  Maybe Int ->
  BuildModel ->
  Text
renderGraphViewWithHistory caps theme dims historyMap mSel model =
  let units = Map.elems (bmUnits model)
      totalUnits = length units
      isActive u = case uiStatus u of
        UnitPlanned -> not (Map.null (uiModules u))
        _ -> True
      (activeUnits, inactiveUnits) = partition isActive units
      foldedGlyph = stateGlyphForSet (tcGlyphSet caps) VisFolded
      foldedLine =
        [ truncateToCols cols ("  " <> paintRoleWithCaps caps theme RoleChromeAccent (foldedGlyph <> " ") <> T.pack (show (length inactiveUnits)) <> " dependencies planned/waiting")
        | not (null inactiveUnits)
        ]
      footer =
        truncateToCols
          cols
          ( paintBoldWithCaps caps theme RoleChromeTextStrong "Overall: "
              <> renderWeightedOverallBar caps theme dynBarWidth (\uid mn -> Map.lookup (uid, mn) historyMap) model
          )
      helpLine = case mSel of
        Just idx -> [truncateToCols cols (paintRoleWithCaps caps theme RoleChromeMutedStrong ("  [Keys: ↑/↓ select (row " <> T.pack (show idx) <> ") | g/m/z view | t warnings | x explain | 1-9 fits | e edit | q detach]"))]
        Nothing -> [truncateToCols cols (paintRoleWithCaps caps theme RoleChromeMutedStrong "  [Keys: g/m/z view | t warnings | x explain | 1-9 fits | ↑/↓ select | q detach]")]
      nLocal = length [() | u <- units, Set.member (uiId u) (bmLocalUnits model)]
      unitsTxt
        | Set.null (bmLocalUnits model) = T.pack (show totalUnits)
        | otherwise = T.pack (show nLocal) <> " local · " <> T.pack (show (totalUnits - nLocal)) <> " deps"
      headerRaw =
        "=== buildr: Graph Frontier (Units: "
          <> unitsTxt
          <> " | Slots: "
          <> T.pack (show (bmBusySlots model))
          <> "/"
          <> T.pack (show (bmTotalSlots model))
          <> ") ==="
      header = truncateToCols cols (paintBoldWithCaps caps theme RoleChromeAccent headerRaw)
      whyLines = [truncateToCols cols l | Just l <- [bottleneckLine caps theme model]]
      -- VIS-3 height budget: the whole frame fits in rows-1 (paintFrame's limit).
      fixedRows = 1 + length whyLines + length foldedLine + 1 + length helpLine
      unitBudget = max 1 (tdRows dims - 1 - fixedRows)
      blocks0 = map unitBlock activeUnits
      -- the selection cursor (↑/↓) walks the module rows actually shown
      shownKeys = concat [map (\m -> (uiId u, miName m)) (p <> r) | (u, p, r, _) <- blocks0]
      selKey = case mSel of
        Just i | i >= 0, (k : _) <- drop i shownKeys -> Just k
        _ -> Nothing
      unitLines
        | null activeUnits = map (renderUnitSummaryWithWidthAndCaps caps theme dynBarWidth cols) (take unitBudget units)
        | otherwise = fitBlocks selKey unitBudget blocks0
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
        pinned = sortOn pinOrder [m | m <- mods, isPinned (miStatus m)]
        recentKeys = [mn | (uid, mn) <- bmRecentDone model, uid == uiId u]
        recent = [m | k <- recentKeys, Just m <- [Map.lookup k (uiModules u)], isModuleDone m]
        shownSet = Set.fromList (map miName (pinned <> recent))
        rest = [m | m <- mods, not (Set.member (miName m) shownSet)]
        count p = length (filter (p . miStatus) rest)
        parts =
          [ T.pack (show n) <> " " <> lbl
          | (n, lbl) <-
              [ (count isDoneSt, "done")
              , (count (== ModPending), "waiting")
              , (count isSkippedSt, "skipped")
              , (count (== ModNotReached), "not reached")
              ]
          , n > 0
          ]
     in (u, pinned, recent, parts)

  renderFoldRow parts =
    truncateToCols
      cols
      ( "    "
          <> paintRoleWithCaps
            caps
            theme
            RoleChromeMuted
            (stateGlyphForSet (tcGlyphSet caps) VisFolded <> " " <> T.intercalate " · " parts)
      )

  fitBlocks selKey budget bs =
    let foldCount parts = if null parts then 0 else 1
        fullCount = sum [1 + length p + length r + foldCount parts | (_, p, r, parts) <- bs]
        noRecCount = sum [1 + length p + foldCount parts | (_, p, _, parts) <- bs]
        renderHeader = renderUnitSummaryWithWidthAndCaps caps theme dynBarWidth cols
        noRecThunks =
          concat
            [ [renderHeader u]
                <> [moduleRow selKey m | m <- p]
                <> [renderFoldRow parts | not (null parts)]
            | (u, p, _, parts) <- bs
            ]
     in if fullCount <= budget
          then
            concat
              [ [renderHeader u]
                  <> [moduleRow selKey m | m <- p]
                  <> [moduleRow selKey m | m <- r]
                  <> [renderFoldRow parts | not (null parts)]
              | (u, p, r, parts) <- bs
              ]
          else
            if noRecCount <= budget
              then noRecThunks
              else
                let keep = max 0 (budget - 1)
                 in take keep noRecThunks
                      <> [ truncateToCols
                             cols
                             ( paintRoleWithCaps
                                 caps
                                 theme
                                 RoleChromeMuted
                                 ("  … " <> T.pack (show (noRecCount - keep)) <> " more rows (window too short)")
                             )
                         ]

  isPinned st = case st of
    ModCompiling _ -> True
    ModFailed _ -> True
    ModBlocked _ -> True
    _ -> False
  pinOrder m = case miStatus m of
    ModFailed _ -> (0 :: Int, 0)
    ModCompiling t -> (1, t)
    _ -> (2, 0)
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
                  Just p -> " (last: " <> p <> ")"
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
        _ ->
          let (n, m) = maximumBy (comparing (\(k, x) -> (k, negate (startOf x)))) cands
              el = case miStatus m of
                ModCompiling t -> formatDurationMs (max 0 ((bmClockNs model - t) `div` 1000000))
                _ -> ""
              what
                | n == 0 = "nothing is waiting on it"
                | n == 1 = "1 module waits on it"
                | otherwise = T.pack (show n) <> " modules wait on it"
           in Just
                ( "  "
                    <> paintBoldWithCaps caps theme RoleStateCompiling "Bottleneck: "
                    <> paintBoldWithCaps caps theme RoleChromeTextStrong (unModuleName (miName m))
                    <> paintRoleWithCaps caps theme RoleChromeMuted (" compiling " <> el <> " · " <> what)
                )
 where
  startOf x = case miStatus x of ModCompiling t -> t; _ -> 0
  unitCandidates u =
    let mods = Map.elems (uiModules u)
        compiling = [m | m <- mods, ModCompiling _ <- [miStatus m]]
     in case compiling of
          [] -> []
          _ ->
            let unfinished = [x | x <- mods, not (isModuleDone x)]
                revDeps =
                  foldl'
                    ( \acc x ->
                        let nm = miName x
                         in Set.foldl' (\a dep -> Map.insertWith (++) dep [nm] a) acc (miDependencies x)
                    )
                    Map.empty
                    unfinished
             in if Map.null revDeps
                  then [(0, m) | m <- compiling]
                  else [(waitingOn revDeps (miName m), m) | m <- compiling]
  -- unfinished modules in the same unit that depend on start, directly or not
  waitingOn revDeps start = go Set.empty [start]
   where
    go seen [] = Set.size seen
    go seen (t : ts) =
      let new = [y | y <- Map.findWithDefault [] t revDeps, y /= start, not (Set.member y seen)]
       in go (foldr Set.insert seen new) (new <> ts)

-- | Formats the default Graph Frontier view (§12.1).
renderGraphView :: BuildModel -> Text
renderGraphView = renderGraphViewThemed rasikaTheme

-- | Formats Graph Frontier view with an explicit theme.
renderGraphViewThemed :: Theme -> BuildModel -> Text
renderGraphViewThemed theme = renderGraphViewSelectedThemed theme Nothing
