-- |
-- Module      : Buildr.Dashboard.Layout
-- Description : Responsive row layout, height-budget fitting, and hierarchy tree builder for Dashboard.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Dashboard.Layout
  ( HierRow (..)
  , fitBudget
  , clipLine
  , paintRoleDash
  , paintBoldDash
  , fmtDurMs
  , padRightCells
  , padLeftCells
  , formatColumns
  , sanPlain
    -- | Builds the grouped @Package -> Component -> Module@ hierarchy rows with
    -- pinning, folding, and left-margin critical-path markers.
  , buildHierarchyRows
  ) where

import Buildr.Caps (TerminalCaps (..))
import Buildr.Dashboard.Projection
  ( CriticalPathInfo (cpNodes)
  , CriticalPathResult (CpPath)
  , DashboardOptions (..)
  , DashboardProjection (..)
  , moduleMeasuredMs
  , roundTo10ms
  )
import Buildr.Event
  ( ModuleName (..)
  , PackageName (..)
  , PlanUnit (..)
  , UnitId (..)
  )
import Buildr.Grammar (GlyphSet (..), VisualState (..), asciiFor, stateGlyphForSet)
import Buildr.Model
  ( BuildModel (..)
  , ModuleInfo (..)
  , ModuleStatus (..)
  , UnitInfo (..)
  , UnitStatus (..)
  )
import Buildr.Terminal.Sanitize (SanitizePolicy (StripAll), sanitize, unSafeText)
import Buildr.Theme (ColorDepth (..), SemanticRole (..), Theme (..), renderColorByDepth, semanticRoleToAnsi16)
import Buildr.Width (truncateToCols, visibleWidth)
import Data.Foldable1 qualified as F1
import Data.Int (Int64)
import Data.List (partition, sortOn)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | One formatted row in the Dashboard hierarchy tree.
data HierRow = HierRow
  { hrPinned :: !Bool
  -- ^ Whether the row must stay visible when vertical height is tight.
  , hrText :: !Text
  -- ^ Pre-formatted, column-aligned line text.
  }

-- | Fits hierarchy rows, analytics lines, and the footer into @availAfterTop@
-- rows using the Rev 1.2 graceful-degradation order: analytics drop first,
-- then the footer, then non-pinned hierarchy rows, preserving pinned rows.
fitBudget ::
  [HierRow] ->
  [HierRow] ->
  [HierRow] ->
  [Text] ->
  Text ->
  Int ->
  ([HierRow], [Text], [Text])
fitBudget allRows pinned other analytics footer availAfterTop
  -- Case 1: everything fits cleanly (preserve tree order)
  | length allRows + length analytics + 1 <= availAfterTop =
      (allRows, analytics, [footer])
  -- Case 2: drop analytics first, keep footer (preserve tree order)
  | length allRows + 1 <= availAfterTop =
      let room = availAfterTop - (length allRows + 1)
       in (allRows, take (max 0 room) analytics, [footer])
  -- Case 3: drop footer too, keep all hierarchy rows (preserve tree order)
  | length allRows <= availAfterTop =
      (allRows, [], [])
  -- Case 4: drop non-pinned (recent Done / folded) rows and show truncation indicator
  | length pinned + 1 <= availAfterTop =
      let roomForOther = max 0 (availAfterTop - length pinned - 1)
          kept = keepInOrder roomForOther allRows
          dropped = length other - min roomForOther (length other)
          truncRow = HierRow False ("… " <> T.pack (show dropped) <> " more rows (window too short)")
       in (kept <> [truncRow], [], [])
  | length pinned <= availAfterTop =
      (pinned, [], [])
  -- Case 5: pinned rows alone exceed budget; truncate to fit strictly within availAfterTop (R-H21).
  | otherwise =
      let keep = max 0 (availAfterTop - 1)
       in (take keep pinned, [], ["! " <> T.pack (show (length pinned - keep)) <> " more pinned rows (window too short)"])
 where
  keepInOrder _ [] = []
  keepInOrder budgetOther (r : rs)
    | hrPinned r = r : keepInOrder budgetOther rs
    | budgetOther > 0 = r : keepInOrder (budgetOther - 1) rs
    | otherwise = keepInOrder 0 rs

-- | Clips a line to @cols@ terminal cells while obeying the active 'GlyphSet'.
clipLine :: GlyphSet -> Int -> Text -> Text
clipLine gs cols txt = asciiFor gs (truncateToCols cols (asciiFor gs txt))

-- | Styles text using a 'SemanticRole' resolved against theme and colour depth.
paintRoleDash :: TerminalCaps -> Theme -> SemanticRole -> Text -> Text
paintRoleDash caps theme role txt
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

-- | Styles bold text using a 'SemanticRole' resolved against theme and colour depth.
paintBoldDash :: TerminalCaps -> Theme -> SemanticRole -> Text -> Text
paintBoldDash caps theme role txt
  | themeName theme == "plain" || tcColorDepth caps == DepthMonochrome = txt
  | otherwise =
      let depth = tcColorDepth caps
       in case Map.lookup role (themePalette theme) of
            Just col -> "\ESC[1m" <> renderColorByDepth depth col role <> txt <> "\ESC[0m"
            Nothing -> "\ESC[1m" <> semanticRoleToAnsi16 role <> txt <> "\ESC[0m"

-- | Formats a duration in milliseconds as @Nms@ or rounded @X.Ys@.
fmtDurMs :: Int64 -> Text
fmtDurMs ms
  | ms < 1000 = T.pack (show ms) <> "ms"
  | otherwise =
      let secs = fromIntegral ms / 1000.0 :: Double
          rounded = (fromIntegral (round (secs * 10.0) :: Int) / 10.0) :: Double
       in T.pack (show rounded) <> "s"

-- | Pads text with trailing spaces to reach @target@ display cells.
padRightCells :: Int -> Text -> Text
padRightCells target txt =
  let w = visibleWidth txt
   in if w >= target then txt else txt <> T.replicate (target - w) " "

-- | Pads text with leading spaces to reach @target@ display cells.
padLeftCells :: Int -> Text -> Text
padLeftCells target txt =
  let w = visibleWidth txt
   in if w >= target then txt else T.replicate (target - w) " " <> txt

-- | Formats the fixed three-column Dashboard layout (@hierarchy@, @stage@, @time@).
formatColumns :: Int -> Text -> Text -> Text -> Text
formatColumns hierW left stage time =
  let l = truncateToCols hierW left
      s = truncateToCols 18 stage
      t = truncateToCols 10 time
   in padRightCells hierW l <> " " <> padRightCells 18 s <> " " <> padLeftCells 10 t

-- | Package group duration: max(finish) - min(start) ONLY when all units have both timestamps.
packageGroupDurationMs :: [UnitInfo] -> Maybe Int64
packageGroupDurationMs units = do
  us <- NE.nonEmpty units
  starts <- traverse uiStartedNs us
  finishes <- traverse uiFinishedNs us
  let lo = F1.minimum starts
      hi = F1.maximum finishes
  if hi >= lo then Just (roundTo10ms (hi - lo)) else Nothing

unitDurationMs :: UnitInfo -> Maybe Int64
unitDurationMs u = case (uiStartedNs u, uiFinishedNs u) of
  (Just s, Just f) | f >= s -> Just (roundTo10ms (f - s))
  _ -> Nothing

-- | Builds the grouped @Package -> Component -> Module@ hierarchy rows with
-- pinning, folding, and left-margin critical-path markers.
buildHierarchyRows ::
  TerminalCaps ->
  Theme ->
  DashboardOptions ->
  DashboardProjection ->
  BuildModel ->
  Int ->
  Bool ->
  [HierRow]

-- | Builds the grouped @Package -> Component -> Module@ hierarchy rows with
-- pinning, folding, and left-margin critical-path markers.
buildHierarchyRows caps theme opts proj model hierW showVersion =
  let gs = tcGlyphSet caps
      recentRank = Map.fromList (zip (bmRecentDone model) [0 :: Int ..])
      unitList = Map.elems (bmUnits model)
      isInactivePlanned u = case uiStatus u of
        UnitPlanned -> Map.null (uiModules u)
        _ -> False
      (inactiveUnits, activeUnits) = partition isInactivePlanned unitList
      shownUnits = if null activeUnits then unitList else activeUnits
      foldedDepsRow =
        [ HierRow
            False
            ( formatColumns
                hierW
                ( paintRoleDash
                    caps
                    theme
                    RoleChromeMuted
                    (stateGlyphForSet gs VisFolded <> " " <> T.pack (show (length inactiveUnits)) <> " dependencies planned/waiting")
                )
                ""
                ""
            )
        | not (null inactiveUnits) && not (null activeUnits)
        ]
      pkgKey u =
        let ver = maybe "" puVersion (Map.lookup (uiId u) (doUnitMeta opts))
         in (uiPackage u, ver)
      compLabel u =
        sanPlain (maybe (unUnitId (uiId u)) puComponent (Map.lookup (uiId u) (doUnitMeta opts)))
      grouped = Map.toAscList (Map.fromListWith (<>) [(pkgKey u, [u]) | u <- shownUnits])

      renderPkg ((pkg, ver), us) =
        let sortedUs = sortOn (\u -> (compLabel u, uiId u)) us
            pkgTitle =
              if showVersion && not (T.null ver)
                then sanPlain (unPackageName pkg) <> "-" <> sanPlain ver
                else sanPlain (unPackageName pkg)
            pkgDur = maybe "" fmtDurMs (packageGroupDurationMs sortedUs)
            pkgStage
              | any (\u -> case uiStatus u of UnitFailed _ _ -> True; _ -> False) sortedUs = "failed"
              | any (\u -> case uiStatus u of UnitBuilding _ -> True; _ -> False) sortedUs = "building"
              | otherwise = ""
            childRows = concatMap renderUnit sortedUs
            pkgPinned = any hrPinned childRows
            pkgRow = HierRow pkgPinned (formatColumns hierW (paintBoldDash caps theme RoleChromeTextStrong pkgTitle) pkgStage pkgDur)
         in pkgRow : childRows

      renderUnit u =
        let lbl = "  " <> compLabel u
            uDur = maybe "" fmtDurMs (unitDurationMs u)
            uStage = case uiStatus u of
              UnitPlanned -> "planned"
              UnitBuilding _ -> "building"
              UnitCompleted _ -> "done"
              UnitFailed _ _ -> "failed"
              UnitStopped -> "stopped"
            unitPinned = case uiStatus u of
              UnitBuilding _ -> True
              UnitFailed _ _ -> True
              _ -> False
            uRow = HierRow unitPinned (formatColumns hierW lbl uStage uDur)
            mods = Map.elems (uiModules u)
            (pinnedMods, foldedMods) = partitionMods recentRank (uiId u) mods
            modRows = map (renderMod (uiId u) gs) pinnedMods
            foldRow = renderFoldSummary gs foldedMods
         in uRow : modRows <> foldRow

      critSet = case dpCriticalPath proj of
        CpPath info -> Set.fromList (cpNodes info)
        _ -> Set.empty

      cpMark gset onCp
        | not onCp = " "
        | otherwise = case gset of
            GlyphRichUnicode -> "▎"
            GlyphBasicUtf8 -> "│"
            GlyphAscii7 -> ">"

      renderMod uid gset mi =
        let (vis, stageTxt, pinned) = modVisualAndStage model uid mi
            glyph = stateGlyphForSet gset vis
            mark = cpMark gset (Set.member (uid, miName mi) critSet)
            nameTxt = "  " <> mark <> " " <> glyph <> " " <> sanPlain (unModuleName (miName mi))
            (mMs, _) = moduleMeasuredMs (bmClockNs model) mi
            tTxt = maybe "" fmtDurMs mMs
         in HierRow pinned (formatColumns hierW nameTxt stageTxt tTxt)

      renderFoldSummary gset ms
        | null ms = []
        | otherwise =
            let count st = length [() | m <- ms, st (miStatus m)]
                nDone = count (\case ModDone _ _ -> True; _ -> False)
                nSkip = count (\case ModSkipped _ -> True; _ -> False)
                nWait = count (\case ModPending -> True; _ -> False)
                nNotR = count (\case ModNotReached -> True; ModInterrupted -> True; _ -> False)
                nUnk = length ms - (nDone + nSkip + nWait + nNotR)
                parts =
                  catMaybes
                    [ if nDone > 0 then Just (T.pack (show nDone) <> " done") else Nothing
                    , if nSkip > 0 then Just (T.pack (show nSkip) <> " skipped") else Nothing
                    , if nWait > 0 then Just (T.pack (show nWait) <> " waiting") else Nothing
                    , if nNotR > 0 then Just (T.pack (show nNotR) <> " not reached") else Nothing
                    , if nUnk > 0 then Just (T.pack (show nUnk) <> " unknown") else Nothing
                    ]
                txt = "    " <> stateGlyphForSet gset VisFolded <> " " <> T.intercalate " · " parts
             in [HierRow False (formatColumns hierW txt "" "")]
   in concatMap renderPkg grouped <> foldedDepsRow

partitionMods :: Map (UnitId, ModuleName) Int -> UnitId -> [ModuleInfo] -> ([ModuleInfo], [ModuleInfo])
partitionMods recentRank uid mods =
  let sortKey m =
        let prio = case miStatus m of
              ModCompiling _ -> 0 :: Int
              ModFailed _ -> 1
              ModBlocked _ -> 2
              ModDone _ _ -> 3
              ModSkipped _ -> 4
              ModPending -> 5
              ModInterrupted -> 6
              ModNotReached -> 7
            rec = fromMaybe maxBound (Map.lookup (uid, miName m) recentRank)
         in (prio, rec, miName m)
      sorted = sortOn sortKey mods
      isHardPinned m = case miStatus m of
        ModCompiling _ -> True
        ModFailed _ -> True
        ModBlocked _ -> True
        _ -> False
      hardPinned = filter isHardPinned sorted
      rest = filter (not . isHardPinned) sorted
      doneRest = [m | m <- rest, case miStatus m of ModDone _ _ -> True; _ -> False]
      (recentDone, olderDone) = splitAt 3 doneRest
      nonDoneRest = [m | m <- rest, case miStatus m of ModDone _ _ -> False; _ -> True]
      shown = sortOn sortKey (hardPinned <> recentDone)
      folded = olderDone <> nonDoneRest
   in (shown, folded)

modVisualAndStage :: BuildModel -> UnitId -> ModuleInfo -> (VisualState, Text, Bool)
modVisualAndStage model uid mi = case miStatus mi of
  ModCompiling _ ->
    let phase = fromMaybe "compiling" (Map.lookup (uid, miName mi) (bmLastPhase model))
     in (VisCompiling, phase, True)
  ModFailed n ->
    (VisFailed, "failed (" <> T.pack (show n) <> ")", True)
  ModBlocked b ->
    (VisBlocked, "blocked: " <> sanPlain (unModuleName b), True)
  ModDone _ _ ->
    (VisDone, "done", False)
  ModSkipped r ->
    (VisSkipped, if T.null r then "skipped" else sanPlain r, False)
  ModPending ->
    (VisWaiting, "waiting", False)
  ModInterrupted ->
    (VisNotReached, "interrupted", False)
  ModNotReached ->
    (VisNotReached, "not reached", False)

-- | Sanitizes untrusted text with 'StripAll' for plain Dashboard labels.
sanPlain :: Text -> Text
sanPlain = unSafeText . sanitize StripAll
