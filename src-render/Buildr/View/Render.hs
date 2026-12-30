-- |
-- Module      : Buildr.View.Render
-- Description : Pure fixed-region, two-layout renderer for the unified drill-down view.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Consumes ONLY 'Buildr.Analytics.BuildReport' and 'Buildr.View.State.ViewState'
-- (zero arithmetic on 'BuildModel'). Reserves fixed header/analytics/footer
-- regions from frame 1 (using @—@ until data arrives) and uses exactly two
-- layouts: side-by-side (>= 100 columns) and stacked (< 100 columns).
-- Every untrusted string passes through 'Buildr.Terminal.Sanitize'.
module Buildr.View.Render
  ( ViewFrame (..)
  , StyledLine
  , StyledViewFrame (..)
  , plainStyledLine
  , truncateStyledToCols
  , wrapStyledLine
  , renderUnifiedFrame
  , renderUnifiedStyledFrame
  , renderBuildSparkline
  ) where

import Buildr.Analytics
  ( BuildCountsReport (..)
  , BuildReport (..)
  , CriticalPathReport (..)
  , CriticalPathStep (..)
  , DiagnosticGroup (..)
  , ModuleReport (..)
  , ModuleStateView (..)
  , PhaseReport (..)
  , SlowestModuleReport (..)
  , SourceExcerpt (..)
  , UnitReport (..)
  , formatAllocBytes
  , formatMsPrecise
  , formatPhaseTime
  , ghcCode
  , moduleStateGlyph
  , moduleStateLabel
  )
import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , ModuleName (..)
  , PackageName (..)
  , SourceSpan (..)
  , UnitId (..)
  )
import Buildr.Model (BuildFinality (..))
import Buildr.Terminal.Sanitize (SanitizePolicy (StripAll), sanitize, unSafeText)
import Buildr.Theme (SemanticRole (..))
import Buildr.View.State
  ( ActivePane (..)
  , FocusNode (..)
  , TreeRow (..)
  , ViewState (..)
  , isLeafFocus
  , visibleTreeRows
  )
import Buildr.Width (charCellWidth, visibleWidth)
import Data.Char (isAlphaNum, isDigit, isSpace, isUpper)
import Data.Int (Int64)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

san :: Text -> Text
san = unSafeText . sanitize StripAll

-- | A sequence of text chunks tagged with 'SemanticRole' for themed rendering.
type StyledLine = [(SemanticRole, Text)]

-- | Structured, backend-independent frame consumed by @brick@/@vty@ or tests.
data ViewFrame = ViewFrame
  { vfHeader :: ![Text]
  -- ^ Fixed 3-line header + summary + critical path / slowest region
  , vfTree :: ![(FocusNode, Text, Bool)]
  -- ^ Left tree rows: @(node, text, isFocused)@
  , vfInspector :: ![Text]
  -- ^ Right (or stacked) inspector lines
  , vfFooter :: !Text
  -- ^ Single context-sensitive key legend / status line
  , vfSideBySide :: !Bool
  -- ^ True when @cols >= 100@
  }
  deriving stock (Eq, Show)

-- | Role-tagged version of 'ViewFrame' consumed by themed renderers such as @brick@/@vty@.
data StyledViewFrame = StyledViewFrame
  { svfHeader :: ![StyledLine]
  , svfTree :: ![(FocusNode, StyledLine, Bool)]
  , svfInspector :: ![StyledLine]
  , svfInspectorRows :: ![(StyledLine, Bool, Bool)]
  -- ^ Inspector lines tagged with @(line, isHighlighted, isLeaf)@.
  , svfFooter :: !StyledLine
  , svfSideBySide :: !Bool
  }
  deriving stock (Eq, Show)

-- | Flattens a 'StyledLine' to plain text, discarding role tags.
plainStyledLine :: StyledLine -> Text
plainStyledLine = T.concat . map snd

seg :: SemanticRole -> Text -> StyledLine
seg r t
  | T.null t = []
  | otherwise = [(r, t)]

-- | Cell-accurate truncation of a 'StyledLine', appending @\"…\"@ if cut.
truncateStyledToCols :: Int -> StyledLine -> StyledLine
truncateStyledToCols cols chunks
  | cols <= 0 = []
  | sum (map (visibleWidth . snd) chunks) <= cols = chunks
  | otherwise = go (cols - 1) chunks
 where
  go _ [] = []
  go remW ((r, t) : rest)
    | remW <= 0 = []
    | w <= remW = (r, t) : go (remW - w) rest
    | otherwise =
        let (taken, _) = takeByWidth remW t
         in [(r, taken <> "…")]
   where
    w = visibleWidth t

takeByWidth :: Int -> Text -> (Text, Text)
takeByWidth budget = go 0 [] . T.unpack
 where
  go _ acc [] = (T.pack (reverse acc), "")
  go used acc (c : cs)
    | w == 0 = go used (c : acc) cs
    | used + w > budget = (T.pack (reverse acc), T.pack (c : cs))
    | otherwise = go (used + w) (c : acc) cs
   where
    w = charCellWidth c

-- | Wraps a 'StyledLine' to at most @cols@ terminal cells on word boundaries,
-- falling back to character breaks for long unbreakable tokens while preserving
-- every chunk's 'SemanticRole'.
wrapStyledLine :: Int -> StyledLine -> [StyledLine]
wrapStyledLine rawCols chunks
  | null chunks = [[]]
  | cols <= 1 = [chunks]
  | sum (map (visibleWidth . snd) chunks) <= cols = [chunks]
  | otherwise = goWords 0 [] (splitStyledWords chunks)
 where
  cols = max 1 rawCols
  splitStyledWords = concatMap (\(r, t) -> map (r,) (splitRuns t))
  splitRuns t
    | T.null t = []
    | otherwise =
        let (tok, rest) = T.span (not . isSpace) t
            (ws, rest2) = T.span isSpace rest
         in filter (not . T.null) [tok, ws] ++ splitRuns rest2

  goWords _ acc [] = [reverse acc | not (null acc)]
  goWords curW acc ((r, tok) : rest)
    | tokW <= cols - curW =
        goWords (curW + tokW) (pushChunk r tok acc) rest
    | T.all isSpace tok =
        -- Drop trailing spaces at line break.
        if null acc
          then goWords 0 [] rest
          else reverse acc : goWords 0 [] rest
    | not (null acc) =
        reverse acc : goWords 0 [] ((r, tok) : rest)
    | otherwise =
        let (headPart, tailPart) = takeByWidth cols tok
            safeHead = if T.null headPart then T.take 1 tok else headPart
            safeTail = if T.null headPart then T.drop 1 tok else tailPart
            line1 = [(r, safeHead)]
            restWords = if T.null safeTail then rest else (r, safeTail) : rest
         in line1 : goWords 0 [] restWords
   where
    tokW = visibleWidth tok

  pushChunk r t ((r0, t0) : xs) | r0 == r = (r0, t0 <> t) : xs
  pushChunk r t xs = (r, t) : xs

-- | Renders a Unicode sparkline over @>= 2@ samples; returns @""@ below 2 samples.
renderBuildSparkline :: [Int64] -> Text
renderBuildSparkline samples
  | length pos < 2 = ""
  | otherwise =
      let lo = foldl' min firstVal pos
          hi = foldl' max firstVal pos
          spanV = max 1 (hi - lo)
          bars = ["▁", "▂", "▃", "▄", "▅", "▆", "▇", "█"]
          pick v =
            let idx = fromIntegral (((v - lo) * 7) `div` spanV) :: Int
             in case drop (max 0 (min 7 idx)) bars of
                  (g : _) -> g
                  [] -> "▁"
       in T.concat (map pick pos)
 where
  pos = filter (> 0) samples
  firstVal = case pos of
    (x : _) -> x
    [] -> 1

-- | Builds the complete fixed-region 'ViewFrame' from 'BuildReport' and 'ViewState'.
renderUnifiedFrame :: BuildReport -> ViewState -> ViewFrame
renderUnifiedFrame rep st =
  let sf = renderUnifiedStyledFrame rep st
   in ViewFrame
        { vfHeader = map plainStyledLine (svfHeader sf)
        , vfTree = [(fn, plainStyledLine ln, foc) | (fn, ln, foc) <- svfTree sf]
        , vfInspector = map plainStyledLine (svfInspector sf)
        , vfFooter = plainStyledLine (svfFooter sf)
        , vfSideBySide = svfSideBySide sf
        }

-- | Builds the role-tagged 'StyledViewFrame' from 'BuildReport' and 'ViewState'.
renderUnifiedStyledFrame :: BuildReport -> ViewState -> StyledViewFrame
renderUnifiedStyledFrame rep st =
  let sideBySide = vsCols st >= 100
      header = renderHeaderStyled rep st
      tree = renderTreeStyled rep st
      inspRows = renderInspectorStyledRows rep st
      inspector = map (\(l, _, _) -> l) inspRows
      footer = renderFooterStyled rep st
   in StyledViewFrame
        { svfHeader = header
        , svfTree = tree
        , svfInspector = inspector
        , svfInspectorRows = inspRows
        , svfFooter = footer
        , svfSideBySide = sideBySide
        }

renderHeaderStyled :: BuildReport -> ViewState -> [StyledLine]
renderHeaderStyled rep st =
  let (outcomeRole, outcomeTxt) = case brFinality rep of
        FinalRunning -> (RoleStateCompiling, "◐ BUILDING")
        FinalSuccess -> (RoleStateDone, "● SUCCESS")
        FinalFailure -> (RoleStateFailed, "✖ FAILED")
        FinalCancelled -> (RoleStateBlocked, "⊘ CANCELLED")
        FinalInterrupted -> (RoleStateOverrun, "◌ INTERRUPTED")
        FinalBuildrError -> (RoleStateFailed, "✖ BUILDR ERROR")
      wallTxt = maybe "—" (\ms -> formatMsPrecise ms <> if brWallIsLive rep then " elapsed" else "") (brWallMs rep)
      slotTxt = case brFinality rep of
        FinalRunning ->
          [T.pack (show (brBusyModules rep)) <> "/" <> T.pack (show (brTotalSlots rep)) <> " modules compiling"]
        _
          | brTotalSlots rep > 0 ->
              [T.pack (show (brTotalSlots rep)) <> " jobs"]
          | otherwise -> []
      metaParts =
        [ maybe "—" (\v -> "GHC " <> san v) (brGhcVersion rep)
        , maybe "—" san (brProfile rep)
        ]
          <> slotTxt
      spark = renderBuildSparkline (brBuildHistoryMs rep)
      trendChunks =
        if T.null spark
          then seg RoleChromeMuted "trend —"
          else
            seg RoleChromeMuted "trend "
              <> seg RoleChromeAccent spark
              <> seg RoleChromeMuted (" (" <> T.pack (show (length (filter (> 0) (brBuildHistoryMs rep)))) <> " builds)")
      line1 =
        seg RoleChromeTextStrong "buildr  "
          <> seg outcomeRole outcomeTxt
          <> seg RoleChromeTextStrong ("   " <> wallTxt)
          <> seg RoleChromeMuted ("   " <> T.intercalate " · " metaParts <> "   ")
          <> trendChunks
      c = brCounts rep
      barW = max 12 (min 36 (vsCols st `div` 3))
      doneN = bcCompiled c + bcUpToDate c
      bar = renderCountBarStyled barW (bcTotal c) doneN (bcFailed c) (bcBlocked c + bcInterrupted c)
      line2 =
        bar
          <> seg RoleChromeMuted "  "
          <> seg (if bcCompiled c > 0 then RoleStateDone else RoleChromeMuted) (T.pack (show (bcCompiled c)) <> " compiled")
          <> seg RoleChromeMuted (" · " <> T.pack (show (bcUpToDate c)) <> " up to date · ")
          <> seg (if bcFailed c > 0 then RoleStateFailed else RoleChromeMuted) (T.pack (show (bcFailed c)) <> " failed")
          <> seg RoleChromeMuted " · "
          <> seg (if bcBlocked c > 0 then RoleStateBlocked else RoleChromeMuted) (T.pack (show (bcBlocked c)) <> " blocked")
          <> (if bcInterrupted c > 0 then seg RoleChromeMuted " · " <> seg RoleStateOverrun (T.pack (show (bcInterrupted c)) <> " interrupted") else [])
          <> (if bcNotReached c > 0 then seg RoleChromeMuted (" · " <> T.pack (show (bcNotReached c)) <> " not reached") else [])
      critChunks = case brCriticalPath rep of
        CprEmpty -> seg RoleChromeMuted "Critical path —"
        CprCyclic cyc -> seg RoleDiagWarning ("Critical path cycle (" <> T.pack (show (length cyc)) <> ")")
        CprSingle s partial ->
          seg RoleChromeAccent "Critical path "
            <> seg RoleChromeText (formatMsPrecise (cpsWallMs s) <> "  ")
            <> seg RoleDiagFilename (san (unModuleName (cpsModule s)))
            <> (if partial then seg RoleChromeMuted " (partial)" else [])
        CprChain steps totalMs partial _ ->
          seg RoleChromeAccent "Critical path "
            <> seg RoleChromeText (formatMsPrecise totalMs <> "  ")
            <> seg RoleDiagFilename (T.intercalate " → " (map (san . unModuleName . cpsModule) (take 5 steps)) <> if length steps > 5 then " → …" else "")
            <> (if partial then seg RoleChromeMuted " (partial)" else [])
      slowChunks = case brSlowestModule rep of
        Nothing -> seg RoleChromeMuted "Slowest —"
        Just sm ->
          seg RoleChromeMuted "Slowest "
            <> seg RoleChromeText (san (unUnitId (smUnit sm)) <> ":" <> san (unModuleName (smModule sm)) <> " ")
            <> seg RoleDiagFilename (formatMsPrecise (smWallMs sm))
      line3 = critChunks <> seg RoleChromeMuted "   " <> slowChunks
   in map (truncateStyledToCols (vsCols st)) [line1, line2, line3]

renderCountBarStyled :: Int -> Int -> Int -> Int -> Int -> StyledLine
renderCountBarStyled w total doneN failedN haltedN
  | total <= 0 = seg RoleStateNotReached (T.replicate w "╌")
  | otherwise =
      let segW n = max 0 (min w ((n * w) `div` total))
          d = segW doneN
          f = min (w - d) (segW failedN)
          h = min (w - d - f) (segW haltedN)
          remW = max 0 (w - d - f - h)
       in seg RoleStateDone (T.replicate d "━")
            <> seg RoleStateFailed (T.replicate f "✖")
            <> seg RoleStateBlocked (T.replicate h "░")
            <> seg RoleStateNotReached (T.replicate remW "╌")

moduleStateRole :: ModuleStateView -> SemanticRole
moduleStateRole = \case
  MsvCompiled -> RoleStateDone
  MsvUpToDate -> RoleStateDoneDim
  MsvCompiling _ -> RoleStateCompiling
  MsvPending -> RoleStateNotReached
  MsvSkipped _ -> RoleStateSkipped
  MsvFailed _ -> RoleStateFailed
  MsvBlocked _ -> RoleStateBlocked
  MsvInterrupted -> RoleStateOverrun
  MsvNotReached -> RoleStateNotReached

unitStatusStyle :: UnitReport -> (SemanticRole, Text)
unitStatusStyle u
  | any (\m -> case mrState m of MsvFailed _ -> True; _ -> False) (urModules u) = (RoleStateFailed, "✖")
  | any (\m -> case mrState m of MsvCompiling _ -> True; _ -> False) (urModules u) = (RoleStateCompiling, "◐")
  | all (\m -> case mrState m of MsvCompiled -> True; MsvUpToDate -> True; MsvSkipped _ -> True; _ -> False) (urModules u)
      && not (null (urModules u)) =
      (RoleStateDone, "●")
  | any (\m -> case mrState m of MsvBlocked _ -> True; _ -> False) (urModules u) = (RoleStateBlocked, "⊘")
  | otherwise = (RoleStateNotReached, "○")

renderUnitCargoBar :: Int -> Int -> Int -> Int -> Int -> Bool -> StyledLine
renderUnitCargoBar w total doneN failedN haltedN isCompiling
  | total <= 0 = []
  | otherwise =
      let segW n = max 0 (min w ((n * w) `div` total))
          d = segW doneN
          f = min (w - d) (segW failedN)
          h = min (w - d - f) (segW haltedN)
          arrow = if isCompiling && d + f + h < w then 1 else 0
          remW = max 0 (w - d - f - h - arrow)
       in seg RoleChromeMuted "["
            <> seg RoleStateDone (T.replicate d "=")
            <> seg RoleStateCompiling (T.replicate arrow ">")
            <> seg RoleStateFailed (T.replicate f "✖")
            <> seg RoleStateBlocked (T.replicate h "░")
            <> seg RoleChromeMuted (T.replicate remW " " <> "] " <> T.pack (show doneN) <> "/" <> T.pack (show total))

renderModuleMiniBar :: Int -> Int64 -> ModuleReport -> StyledLine
renderModuleMiniBar w maxMs mr = case mrState mr of
  MsvCompiled -> case mrWallMs mr of
    Just ms
      | ms > 0 ->
          let filled = max 1 (min w (fromIntegral ((ms * fromIntegral w + maxMs - 1) `div` max 1 maxMs)))
           in seg RoleStateDone (T.replicate filled "█") <> seg RoleChromeMuted (T.replicate (w - filled) " ")
    _ -> seg RoleChromeMuted (T.replicate w " ")
  MsvUpToDate -> seg RoleStateDoneDim (T.replicate w "·")
  MsvCompiling _ ->
    let tip = "==>"
        pad = max 0 (w - T.length tip)
     in seg RoleStateCompiling (T.take w tip) <> seg RoleChromeMuted (T.replicate pad " ")
  MsvFailed _ -> seg RoleStateFailed (T.replicate w "✖")
  MsvBlocked _ -> seg RoleStateBlocked (T.replicate w "░")
  MsvInterrupted -> seg RoleStateOverrun (T.replicate w "-")
  MsvPending -> seg RoleChromeMuted (T.replicate w " ")
  MsvSkipped _ -> seg RoleChromeMuted (T.replicate w " ")
  MsvNotReached -> seg RoleChromeMuted (T.replicate w " ")

renderPhaseBar :: Int -> Int64 -> Int64 -> StyledLine
renderPhaseBar w us maxUs
  | us <= 0 = seg RoleChromeMuted (T.replicate w " ")
  | otherwise =
      let filled = max 1 (min w (fromIntegral ((us * fromIntegral w + maxUs - 1) `div` max 1 maxUs)))
       in seg RolePhaseTypecheck (T.replicate filled "█") <> seg RoleChromeMuted (T.replicate (w - filled) " ")

phaseDurationUs :: PhaseReport -> Int64
phaseDurationUs p = case prTimeUs p of
  Just u | u > 0 -> u
  _ -> max 0 (prTimeMs p) * 1000

renderTreeStyled :: BuildReport -> ViewState -> [(FocusNode, StyledLine, Bool)]
renderTreeStyled rep st =
  let unitMap = Map.fromList [(urId u, u) | u <- brUnits rep]
      maxModMs =
        foldl'
          max
          1
          [ ms
          | u <- brUnits rep
          , m <- urModules u
          , MsvCompiled <- [mrState m]
          , Just ms <- [mrWallMs m]
          , ms > 0
          ]
      rows = visibleTreeRows rep st
   in map (renderRow unitMap maxModMs) rows
 where
  renderRow unitMap maxModMs = \case
    TrUnit uid ->
      let chunks = case Map.lookup uid unitMap of
            Nothing -> seg RoleChromeTextStrong (san (unUnitId uid))
            Just u ->
              let expGlyph = if Set.member uid (vsExpandedUnits st) then "▾ " else "▸ "
                  comp = maybe "" (\k -> " · " <> san k) (urComponent u)
                  w = maybe "—" formatMsPrecise (urWallMs u)
                  (stRole, stGlyph) = unitStatusStyle u
                  mods = urModules u
                  totalN = length mods
                  doneN = length [() | m <- mods, case mrState m of MsvCompiled -> True; MsvUpToDate -> True; MsvSkipped _ -> True; _ -> False]
                  failN = length [() | m <- mods, case mrState m of MsvFailed _ -> True; _ -> False]
                  haltN = length [() | m <- mods, case mrState m of MsvBlocked _ -> True; MsvInterrupted -> True; _ -> False]
                  isComp = any (\m -> case mrState m of MsvCompiling _ -> True; _ -> False) mods
                  barChunks =
                    if totalN > 0
                      then seg RoleChromeMuted "  " <> renderUnitCargoBar 8 totalN doneN failN haltN isComp
                      else []
               in seg RoleChromeMuted expGlyph
                    <> seg RoleSynFunction (san (unPackageName (urPackage u)))
                    <> seg RoleChromeMuted comp
                    <> seg RoleChromeMuted "  "
                    <> seg stRole stGlyph
                    <> barChunks
                    <> seg RoleSynComment ("  " <> w)
          focused = vsFocus st == FnUnit uid
       in (FnUnit uid, chunks, focused)
    TrModule uid mn ->
      let mInfo = do
            u <- Map.lookup uid unitMap
            find (\m -> mrName m == mn) (urModules u)
          chunks = case mInfo of
            Nothing -> seg RoleChromeText ("  " <> san (unModuleName mn))
            Just mr ->
              let markChunk =
                    if mrOnCriticalPath mr
                      then seg RoleChromeMark "▎"
                      else seg RoleChromeText " "
                  stRole = moduleStateRole (mrState mr)
                  glyph = moduleStateGlyph (mrState mr)
                  nameRole = case mrState mr of
                    MsvFailed _ -> RoleStateFailed
                    MsvCompiling _ -> RoleStateCompiling
                    MsvUpToDate -> RoleStateDoneDim
                    _ -> RoleSynType
                  w = maybe "—" (\ms -> formatMsPrecise ms <> if mrWallIsLive mr then "*" else "") (mrWallMs mr)
               in seg RoleChromeText "  "
                    <> markChunk
                    <> seg stRole glyph
                    <> seg RoleChromeText " "
                    <> seg nameRole (san (unModuleName mn))
                    <> seg RoleChromeMuted "  "
                    <> renderModuleMiniBar 6 maxModMs mr
                    <> seg RoleSynComment (" " <> w)
          focused = vsFocus st == FnModule uid mn
       in (FnModule uid mn, chunks, focused)

renderInspectorStyledRows :: BuildReport -> ViewState -> [(StyledLine, Bool, Bool)]
renderInspectorStyledRows rep st =
  let active = vsActivePane st == PaneInspector
      selIdx = vsInspectorIdx st
      plain ln = (ln, False, False)
      sel i ln = (ln, active && i == selIdx, False)
      leafLn ln = (ln, active, True)
   in case vsFocus st of
        FnBuild -> renderBuildOverviewRows rep active selIdx
        FnGraph -> renderGraphInspectorRows rep active selIdx
        FnCriticalPath -> renderCriticalPathInspectorRows rep active selIdx
        FnDiagnostics -> renderDiagnosticsListRows rep st active selIdx
        FnHistory -> case renderHistoryInspector rep of
          (h : rest) -> leafLn h : map plain rest
          [] -> []
        FnUnit uid -> renderUnitInspectorRows rep uid active selIdx
        FnModule uid mn -> renderModuleInspectorRows rep uid mn active selIdx
        FnPhase uid mn ph -> case renderPhaseInspector rep uid mn ph of
          (h : rest) -> leafLn h : map plain rest <> [plain [], plain (seg RoleChromeMuted "End of drill-down (Esc/← to go back)")]
          [] -> []
        FnDiagnostic dId ->
          let base = renderDiagnosticInspector rep dId
           in if isLeafFocus rep st
                then case base of
                  (h : rest) -> leafLn h : map plain rest <> [plain [], plain (seg RoleChromeMuted "End of drill-down (Esc/← to go back)")]
                  [] -> []
                else map plain base <> [plain [], sel 0 (seg RoleChromeAccent "→ Open source excerpt")]
        FnSource uid mn dId -> case renderSourceInspector rep uid mn dId of
          (h : rest) -> leafLn h : map plain rest <> [plain [], plain (seg RoleChromeMuted "End of drill-down (Esc/← to go back)")]
          [] -> []

renderBuildOverviewRows :: BuildReport -> Bool -> Int -> [(StyledLine, Bool, Bool)]
renderBuildOverviewRows rep active selIdx =
  let navItems =
        [ seg RoleChromeAccent "→ " <> seg RoleChromeText "Package graph"
        , seg RoleChromeAccent "→ " <> seg RoleChromeText "Diagnostics (" <> seg RoleChromeText (T.pack (show (length (brDiagnostics rep)))) <> seg RoleChromeText ")"
        , seg RoleChromeAccent "→ " <> seg RoleChromeText "Build history"
        ]
          <> [seg RoleChromeAccent "→ " <> seg RoleChromeText "Critical path" | case brCriticalPath rep of CprEmpty -> False; _ -> True]
      navRows = [(ln, active && i == selIdx, False) | (i, ln) <- zip [0 :: Int ..] navItems]
   in map (\l -> (l, False, False)) (renderBuildOverview rep) <> (([], False, False) : navRows)

kvLine :: Text -> Text -> StyledLine
kvLine k v = seg RoleChromeMuted k <> seg RoleChromeText v

renderBuildOverview :: BuildReport -> [StyledLine]
renderBuildOverview rep =
  [ seg RoleChromeAccent "Build overview"
  , seg RoleChromeMuted "Errors "
      <> seg (if brErrorCount rep > 0 then RoleDiagError else RoleChromeText) (T.pack (show (brErrorCount rep)))
      <> seg RoleChromeMuted " · Warnings "
      <> seg (if brWarningCount rep > 0 then RoleDiagWarning else RoleChromeText) (T.pack (show (brWarningCount rep)))
  , kvLine "Comparison " (maybe "—" san (brComparisonLine rep))
  , kvLine
      "Usual time "
      ( maybe
          "—"
          (\ms -> formatMsPrecise ms <> " (" <> T.pack (show (brUsualBuildSamples rep)) <> " builds)")
          (brUsualBuildMs rep)
      )
  , kvLine "Graph " (if brGraphComplete rep then "complete (reported)" else "partial (source/ghc scan; intra-unit)")
  ]
    <> ( if null (brPhaseTotals rep)
           then [seg RoleChromeMuted "Phases —"]
           else
             seg RoleChromeAccent "Phases (reported sum)"
               : map (\p -> seg RolePhaseTypecheck ("  " <> san (prName p)) <> seg RoleChromeMuted ("  " <> formatPhaseTime (prTimeMs p) (prTimeUs p) <> "  " <> formatAllocBytes (prAllocBytes p))) (take 6 (brPhaseTotals rep))
       )
    <> ( if null (brLinking rep)
           then []
           else [] : seg RoleChromeAccent "Linking" : map (\(u, tgt) -> seg RoleChromeText ("  " <> san (unUnitId u)) <> seg RoleChromeMuted " → " <> seg RoleDiagFilename (san tgt)) (take 6 (brLinking rep))
       )
    <> ( if null (brCabalLogs rep)
           then []
           else [] : seg RoleChromeAccent "Cabal output" : map (\l -> seg RoleChromeMuted ("  " <> san l)) (take 8 (brCabalLogs rep))
       )

renderGraphInspectorRows :: BuildReport -> Bool -> Int -> [(StyledLine, Bool, Bool)]
renderGraphInspectorRows rep active selIdx =
  let units = brUnits rep
      localUnits = [u | u <- units, not (null (urModules u))]
      shownUnits = if null localUnits then units else localUnits
      unitMap = Map.fromList [(urId u, u) | u <- shownUnits]
      depSet = Set.fromList [d | u <- shownUnits, d <- urDependencies u, Map.member d unitMap]
      roots = [u | u <- shownUnits, Set.notMember (urId u) depSet]
      startNodes = if null roots then shownUnits else roots
      selUnit = case drop (max 0 selIdx) shownUnits of
        (u : _) | active -> Just (urId u)
        _ -> Nothing
      graphTag = if brGraphComplete rep then "complete" else "partial (source/ghc scan; intra-unit)"
      header =
        seg RoleChromeAccent ("Package graph (" <> T.pack (show (length shownUnits)) <> " units · " <> graphTag <> ")")
      renderUnitLabel u =
        let (stRole, stGlyph) = unitStatusStyle u
            w = maybe "—" formatMsPrecise (urWallMs u)
            comp = maybe "" (\k -> " · " <> san k) (urComponent u)
            mods = urModules u
            doneN = length [() | m <- mods, case mrState m of MsvCompiled -> True; MsvUpToDate -> True; MsvSkipped _ -> True; _ -> False]
            countTxt = if null mods then "" else "  " <> T.pack (show doneN) <> "/" <> T.pack (show (length mods))
         in seg stRole stGlyph
              <> seg RoleChromeText " "
              <> seg RoleSynFunction (san (unPackageName (urPackage u)))
              <> seg RoleChromeMuted comp
              <> seg RoleChromeMuted countTxt
              <> seg RoleSynComment ("  " <> w)
      goTree visited prefix isLast uid =
        let branch = if isLast then "└── " else "├── "
            nextPrefix = prefix <> if isLast then "    " else "│   "
         in case Map.lookup uid unitMap of
              Nothing -> [(seg RoleChromeMuted (prefix <> branch <> san (unUnitId uid)), Nothing)]
              Just u
                | Set.member uid visited ->
                    [(seg RoleChromeMuted (prefix <> branch) <> seg RoleSynFunction (san (unPackageName (urPackage u))) <> seg RoleDiagWarning " (cycle)", Just uid)]
                | otherwise ->
                    let visited' = Set.insert uid visited
                        localDeps = [d | d <- urDependencies u, Map.member d unitMap]
                        extCount = length [() | d <- urDependencies u, not (Map.member d unitMap)]
                        extNote = [seg RoleChromeMuted ("  (+" <> T.pack (show extCount) <> " ext)") | extCount > 0]
                        nodeLine = seg RoleChromeMuted (prefix <> branch) <> renderUnitLabel u <> concat extNote
                        childLines = concat [goTree visited' nextPrefix (i == length localDeps - 1) d | (i, d) <- zip [0 :: Int ..] localDeps]
                     in (nodeLine, Just uid) : childLines
      body =
        concatMap
          ( \u ->
              let localDeps = [d | d <- urDependencies u, Map.member d unitMap]
                  extCount = length [() | d <- urDependencies u, not (Map.member d unitMap)]
                  extNote = if extCount > 0 then seg RoleChromeMuted ("  (+" <> T.pack (show extCount) <> " ext)") else []
                  rootLine = renderUnitLabel u <> extNote
                  visited0 = Set.singleton (urId u)
                  children = concat [goTree visited0 "" (i == length localDeps - 1) d | (i, d) <- zip [0 :: Int ..] localDeps]
               in (rootLine, Just (urId u)) : children
          )
          (take 20 startNodes)
      markFirst _ [] = []
      markFirst marked ((ln, mUid) : rest) =
        let hit = not marked && isJustEq mUid selUnit
         in (ln, hit, False) : markFirst (marked || hit) rest
      isJustEq (Just a) (Just b) = a == b
      isJustEq _ _ = False
   in if null shownUnits
        then [(header, False, False), (seg RoleChromeMuted "No units discovered yet (—).", False, False)]
        else (header, False, False) : markFirst False (take 120 body)

renderCriticalPathInspectorRows :: BuildReport -> Bool -> Int -> [(StyledLine, Bool, Bool)]
renderCriticalPathInspectorRows rep active selIdx = case brCriticalPath rep of
  CprEmpty -> [(seg RoleChromeAccent "Critical path", active, True), (seg RoleChromeMuted "No measured modules yet (—).", False, False)]
  CprCyclic cyc ->
    (seg RoleDiagWarning "Critical path — cycle detected", active, True)
      : [(seg RoleChromeText ("  " <> san (unUnitId u) <> ":" <> san (unModuleName m)), False, False) | (u, m) <- take 20 cyc]
  CprSingle s partial ->
    [ (seg RoleChromeAccent "Critical path (single measured module)" <> (if partial then seg RoleChromeMuted " · partial graph" else []), False, False)
    , (seg RoleChromeText ("  " <> san (unUnitId (cpsUnit s)) <> ":" <> san (unModuleName (cpsModule s)) <> "  ") <> seg RoleDiagFilename (formatMsPrecise (cpsWallMs s)), active && selIdx == 0, False)
    ]
  CprChain steps totalMs partial dropped ->
    [ (seg RoleChromeAccent "Critical path  " <> seg RoleChromeTextStrong (formatMsPrecise totalMs) <> (if partial then seg RoleChromeMuted " (partial graph)" else []), False, False)
    , (seg RoleChromeMuted (if dropped > 0 then "Invalid edges ignored: " <> T.pack (show dropped) else "All chain edges measured (estimates excluded)"), False, False)
    ]
      <> [ ( seg RoleDiagFilename "  → " <> seg RoleChromeText (san (unUnitId (cpsUnit s)) <> ":" <> san (unModuleName (cpsModule s)) <> "  ") <> seg RoleDiagFilename (formatMsPrecise (cpsWallMs s))
           , active && i == selIdx
           , False
           )
         | (i, s) <- zip [0 :: Int ..] steps
         ]

renderDiagnosticsListRows :: BuildReport -> ViewState -> Bool -> Int -> [(StyledLine, Bool, Bool)]
renderDiagnosticsListRows rep st active selIdx =
  let ds =
        if vsShowWarnings st
          then brDiagnostics rep
          else filter (\g -> diagSeverity (dgPayload g) /= SeverityWarning) (brDiagnostics rep)
   in if null ds
        then [(seg RoleChromeAccent "Diagnostics", active, True), (seg RoleChromeMuted "None recorded.", False, False)]
        else
          (seg RoleChromeAccent ("Diagnostics (" <> T.pack (show (length ds)) <> ")"), False, False)
            : [(formatDiagSummary g, active && i == selIdx, False) | (i, g) <- zip [0 :: Int ..] ds]
 where
  formatDiagSummary g =
    let p = dgPayload g
        (sevRole, sev) = case diagSeverity p of
          SeverityError -> (RoleDiagError, "✖")
          SeverityWarning -> (RoleDiagWarning, "▲")
          SeverityInfo -> (RoleDiagAdvice, "ℹ")
        cd = maybe [] (\c -> seg RoleDiagCode (" [" <> ghcCode c <> "]")) (diagCode p)
        firstMsg = case diagMessage p of (x : _) -> san x; [] -> ""
        repTxt = if dgRepeatCount g > 1 then " (×" <> T.pack (show (dgRepeatCount g)) <> ")" else ""
     in seg sevRole ("  " <> sev) <> cd <> seg RoleChromeMuted repTxt <> seg RoleChromeText (" " <> firstMsg)

renderHistoryInspector :: BuildReport -> [StyledLine]
renderHistoryInspector rep =
  let pos = filter (> 0) (brBuildHistoryMs rep)
      spark = renderBuildSparkline pos
   in if length pos < 2
        then [seg RoleChromeAccent "Build history", seg RoleChromeMuted "Need at least 2 comparable builds to show trend."]
        else
          [ seg RoleChromeAccent ("Build history (" <> T.pack (show (length pos)) <> " builds)")
          , seg RoleChromeMuted "Trend  " <> seg RoleChromeAccent spark
          ]
            <> map (\ms -> seg RoleChromeText ("  " <> formatMsPrecise ms)) (reverse (take 10 (reverse pos)))

renderUnitInspectorRows :: BuildReport -> UnitId -> Bool -> Int -> [(StyledLine, Bool, Bool)]
renderUnitInspectorRows rep uid active selIdx = case find (\u -> urId u == uid) (brUnits rep) of
  Nothing -> [(seg RoleChromeAccent "Unit", active, True), (seg RoleChromeMuted "Not found.", False, False)]
  Just u ->
    let plain ln = (ln, False, False)
        mods = urModules u
        maxModMs = foldl' max 1 [ms | m <- mods, MsvCompiled <- [mrState m], Just ms <- [mrWallMs m], ms > 0]
        hdr =
          [ seg RoleChromeTextStrong (san (unPackageName (urPackage u)) <> maybe "" (\v -> "-" <> san v) (urVersion u))
              <> maybe [] (\k -> seg RoleChromeMuted (" · " <> san k)) (urComponent u)
          , kvLine "Unit id  " (san (unUnitId (urId u)))
          , kvLine "Wall     " (maybe "—" formatMsPrecise (urWallMs u))
          , kvLine "Modules  " (T.pack (show (length mods)))
          , kvLine "Graph    " (if urGraphComplete u then "complete" else "partial")
          , kvLine "Rebuild  " (maybe "—" san (urRebuildReason u))
          ]
        modRows =
          if null mods
            then [plain (seg RoleChromeMuted "Modules —")]
            else
              plain (seg RoleChromeAccent "Modules (Enter to inspect)")
                : [ ( seg (moduleStateRole (mrState m)) (moduleStateGlyph (mrState m))
                        <> seg RoleChromeText (" " <> san (unModuleName (mrName m)) <> "  ")
                        <> renderModuleMiniBar 6 maxModMs m
                        <> seg RoleSynComment (" " <> maybe "—" formatMsPrecise (mrWallMs m))
                    , active && i == selIdx
                    , False
                    )
                  | (i, m) <- zip [0 :: Int ..] mods
                  ]
        depRows =
          if null (urDependencies u)
            then [plain (kvLine "Deps     " "none")]
            else plain (seg RoleChromeAccent "Deps") : map (\d -> plain (seg RoleChromeMuted ("  " <> san (unUnitId d)))) (take 12 (urDependencies u))
     in map plain hdr <> [plain []] <> modRows <> [plain []] <> depRows

renderModuleInspectorRows :: BuildReport -> UnitId -> ModuleName -> Bool -> Int -> [(StyledLine, Bool, Bool)]
renderModuleInspectorRows rep uid mn active selIdx = case findMod rep uid mn of
  Nothing -> [(seg RoleChromeAccent "Module", active, True), (seg RoleChromeMuted "Not found.", False, False)]
  Just mr ->
    let plain ln = (ln, False, False)
        wallTxt = maybe "—" (\ms -> formatMsPrecise ms <> if mrWallIsLive mr then " (elapsed)" else " (observed)") (mrWallMs mr)
        phaseTxt = maybe "—" (\ms -> formatMsPrecise ms <> " (reported)") (mrPhaseWorkMs mr)
        allocTxt = maybe "—" formatAllocBytes (mrAllocBytes mr)
        histSpark = renderBuildSparkline (mrHistoryMs mr)
        histLine =
          if T.null histSpark
            then kvLine "History  " "—"
            else seg RoleChromeMuted "History  " <> seg RoleChromeAccent histSpark <> seg RoleChromeMuted (" (" <> T.pack (show (length (mrHistoryMs mr))) <> " runs)")
        stRole = moduleStateRole (mrState mr)
        diags = mrDiagnostics mr
        nDiags = length diags
        phases = mrPhases mr
        hdr =
          [ seg RoleChromeTextStrong (san (unModuleName (mrName mr)) <> "   ")
              <> seg stRole (moduleStateGlyph (mrState mr) <> " " <> san (moduleStateLabel (mrState mr)))
          , seg RoleChromeMuted (san (unUnitId (mrUnit mr)))
              <> if null (mrSourcePath mr) then [] else seg RoleChromeMuted " · " <> seg RoleDiagFilename (san (T.pack (mrSourcePath mr)))
          , []
          , seg RoleChromeMuted "Wall " <> seg RoleChromeText wallTxt <> seg RoleChromeMuted "   Phase work " <> seg RoleChromeText phaseTxt <> seg RoleChromeMuted "   Alloc " <> seg RoleChromeText allocTxt
          , kvLine "Last phase  " (maybe "—" (\p -> "last: " <> san p) (mrLastPhase mr))
          , seg RoleChromeMuted "Imports " <> seg RoleChromeText (T.pack (show (length (mrImports mr)))) <> seg RoleChromeMuted "   Imported by " <> seg RoleChromeText (T.pack (show (length (mrImportedBy mr))))
          , seg RoleChromeMuted "Diagnostics  "
              <> seg (if null diags then RoleChromeText else RoleDiagError) (T.pack (show nDiags))
              <> seg RoleChromeMuted "   Blocks "
              <> seg (if mrBlocksCount mr > 0 then RoleStateBlocked else RoleChromeText) (T.pack (show (mrBlocksCount mr)))
              <> seg RoleChromeMuted " module(s) (derived)"
          , histLine
          ]
        diagRows =
          if null diags
            then []
            else
              plain []
                : plain (seg RoleChromeAccent "Diagnostics (Enter for source)")
                : concat
                  [ case renderCompactDiag g of
                      (dHdr : dRest) -> (dHdr, active && i == selIdx, False) : map plain dRest
                      [] -> []
                  | (i, g) <- zip [0 :: Int ..] diags
                  ]
        phaseRows =
          if null phases
            then [plain (seg RoleChromeMuted "Phases —")]
            else
              let nameW = min 22 (foldl' max 1 (map (T.length . san . prName) phases))
                  maxUs = foldl' max 1 (map phaseDurationUs phases)
                  fmtPhase p =
                    let rawNm = san (prName p)
                        clipped = if T.length rawNm > nameW then T.take (nameW - 1) rawNm <> "…" else rawNm
                        nm = T.justifyLeft nameW ' ' clipped
                        bar = renderPhaseBar 10 (phaseDurationUs p) maxUs
                     in seg RolePhaseTypecheck ("  " <> nm <> "  ")
                          <> bar
                          <> seg RoleChromeMuted ("  " <> formatPhaseTime (prTimeMs p) (prTimeUs p) <> "  " <> formatAllocBytes (prAllocBytes p))
               in plain (seg RoleChromeAccent "Phases (Enter to inspect)")
                    : [(fmtPhase p, active && (nDiags + i) == selIdx, False) | (i, p) <- zip [0 :: Int ..] phases]
     in map plain hdr <> diagRows <> [plain []] <> phaseRows

renderCompactDiag :: DiagnosticGroup -> [StyledLine]
renderCompactDiag g =
  let p = dgPayload g
      (sevRole, sev) = case diagSeverity p of
        SeverityError -> (RoleDiagError, "✖ error")
        SeverityWarning -> (RoleDiagWarning, "▲ warning")
        SeverityInfo -> (RoleDiagAdvice, "ℹ info")
      cd = maybe [] (\c -> seg RoleDiagCode (" [" <> ghcCode c <> "]")) (diagCode p)
   in (seg sevRole sev <> cd) : map (\l -> seg RoleChromeText "  " <> highlightDiagLine (san l)) (take 4 (diagMessage p))

renderPhaseInspector :: BuildReport -> UnitId -> ModuleName -> Text -> [StyledLine]
renderPhaseInspector rep uid mn phName = case findMod rep uid mn of
  Nothing -> [seg RoleChromeAccent "Phase", seg RoleChromeMuted "Module not found."]
  Just mr -> case find (\p -> prName p == phName) (mrPhases mr) of
    Nothing -> [seg RoleChromeAccent "Phase", seg RoleChromeMuted "Phase not found."]
    Just pr ->
      [ seg RoleChromeTextStrong (san (unModuleName mn)) <> seg RoleChromeMuted " › " <> seg RolePhaseTypecheck (san (prName pr))
      , kvLine "Reported time  " (formatPhaseTime (prTimeMs pr) (prTimeUs pr))
      , kvLine "Reported alloc " (formatAllocBytes (prAllocBytes pr))
      , seg RoleChromeMuted "Note: GHC timing output does not expose per-function breakdown."
      ]

renderDiagnosticInspector :: BuildReport -> Int -> [StyledLine]
renderDiagnosticInspector rep dId = case find (\g -> dgId g == dId) (brDiagnostics rep) of
  Nothing -> [seg RoleChromeAccent "Diagnostic", seg RoleChromeMuted "Not found."]
  Just g ->
    let p = dgPayload g
        (sevRole, sev) = case diagSeverity p of
          SeverityError -> (RoleDiagError, "✖ error")
          SeverityWarning -> (RoleDiagWarning, "▲ warning")
          SeverityInfo -> (RoleDiagAdvice, "ℹ info")
        cd = maybe [] (\c -> seg RoleDiagCode (" [" <> ghcCode c <> "]")) (diagCode p)
        repTxt = if dgRepeatCount g > 1 then seg RoleChromeMuted (" (×" <> T.pack (show (dgRepeatCount g)) <> ")") else []
        sp = diagSpan p
        loc =
          if null (spanFile sp)
            then "<no source location>"
            else san (T.pack (spanFile sp)) <> ":" <> T.pack (show (spanStartLine sp)) <> ":" <> T.pack (show (spanStartCol sp))
        excLines = maybe [] (renderExcerptLines sp) (dgExcerpt g)
     in [seg sevRole sev <> cd <> repTxt, seg RoleDiagFilename loc, []]
          <> excLines
          <> map (highlightDiagLine . san) (diagMessage p)
          <> ( if null (diagHints p)
                 then []
                 else [] : seg RoleDiagHelp "Hints" : map (\h -> seg RoleDiagHelp "  • " <> highlightDiagLine (san h)) (diagHints p)
             )

-- | Lightweight pure Haskell tokenizer for source-excerpt lines using the theme's
-- @syn.*@ roles. Preserves every character verbatim.
highlightHaskellLine :: Text -> StyledLine
highlightHaskellLine = go . T.unpack
 where
  keywords =
    [ "module"
    , "import"
    , "qualified"
    , "where"
    , "let"
    , "in"
    , "case"
    , "of"
    , "if"
    , "then"
    , "else"
    , "do"
    , "data"
    , "type"
    , "newtype"
    , "class"
    , "instance"
    , "deriving"
    , "forall"
    ]
  isOpChar c = c `elem` (":->=<|+*&!.$^~#\\/?@," :: String)
  go [] = []
  go cs@('-' : '-' : _) = [(RoleSynComment, T.pack cs)]
  go ('"' : rest) =
    let (body, after) = scanLit '"' rest
     in (RoleSynString, T.pack ('"' : body)) : go after
  go (c : rest)
    | isSpace c =
        let (ws, after) = span isSpace (c : rest)
         in (RoleChromeText, T.pack ws) : go after
    | isDigit c =
        let (num, after) = span (\x -> isDigit x || x == '.' || x == '_') (c : rest)
         in (RoleSynNumber, T.pack num) : go after
    | isUpper c =
        let (ident, after) = span (\x -> isAlphaNum x || x == '_' || x == '\'' || x == '.') (c : rest)
         in (RoleSynType, T.pack ident) : go after
    | isAlphaNum c || c == '_' =
        let (ident, after) = span (\x -> isAlphaNum x || x == '_' || x == '\'') (c : rest)
            r = if ident `elem` keywords then RoleChromeAccent else RoleSynFunction
         in (r, T.pack ident) : go after
    | isOpChar c =
        let (op, after) = span isOpChar (c : rest)
         in (RoleSynOperator, T.pack op) : go after
    | otherwise = (RoleChromeText, T.singleton c) : go rest

  scanLit _ [] = ([], [])
  scanLit q ('\\' : x : xs) =
    let (b, a) = scanLit q xs
     in ('\\' : x : b, a)
  scanLit q (x : xs)
    | x == q = ([q], xs)
    | otherwise =
        let (b, a) = scanLit q xs
         in (x : b, a)

-- | Highlights GHC backticked identifiers/types (@\`Text'@, @\`formatCents'@) in diagnostic prose.
highlightDiagLine :: Text -> StyledLine
highlightDiagLine = go . T.unpack
 where
  go [] = []
  go ('`' : rest) =
    let (inner, after) = break (\x -> x == '\'' || x == '`') rest
     in case after of
          (q : xs) ->
            let role = case inner of
                  (h : _) | isUpper h -> RoleSynType
                  _ -> RoleSynFunction
             in (RoleSynOperator, "`") : (role, T.pack inner) : (RoleSynOperator, T.singleton q) : go xs
          [] -> [(RoleChromeText, T.pack ('`' : rest))]
  go cs =
    let (plain, rest) = break (== '`') cs
     in (RoleChromeText, T.pack plain) : go rest

renderSourceInspector :: BuildReport -> UnitId -> ModuleName -> Int -> [StyledLine]
renderSourceInspector rep _uid _mn = renderDiagnosticInspector rep

renderExcerptLines :: SourceSpan -> SourceExcerpt -> [StyledLine]
renderExcerptLines sp ex = case seError ex of
  Just err -> [seg RoleChromeMuted ("Source excerpt unavailable: " <> san err), []]
  Nothing ->
    seg RoleChromeMuted "Source excerpt (added by buildr)"
      : concatMap (fmtLine sp) (seLines ex)
        <> [[]]
 where
  fmtLine s (lnNo, txt) =
    let num = T.justifyRight 4 ' ' (T.pack (show lnNo))
        row = seg RoleDiagGutter (num <> " │ ") <> highlightHaskellLine (san txt)
        col = max 1 (spanStartCol s)
        w = if spanEndLine s == lnNo && spanEndCol s > col then spanEndCol s - col else 1
     in if lnNo == spanStartLine s && spanStartCol s > 0
          then [row, seg RoleDiagGutter "     │ " <> seg RoleChromeText (T.replicate (col - 1) " ") <> seg RoleDiagError (T.replicate w "^")]
          else [row]

findMod :: BuildReport -> UnitId -> ModuleName -> Maybe ModuleReport
findMod rep uid mn = do
  u <- find (\ur -> urId ur == uid) (brUnits rep)
  find (\mr -> mrName mr == mn) (urModules u)

renderFooterStyled :: BuildReport -> ViewState -> StyledLine
renderFooterStyled rep st
  | vsSearchActive st =
      truncateStyledToCols
        cols
        ( seg RoleChromeAccent "find: "
            <> seg RoleChromeText (san (vsSearchQuery st))
            <> seg RoleChromeMuted "   Enter keep · Esc clear"
        )
  | Just msg <- vsStatusNotice st =
      fitFooterStyled cols (seg RoleChromeAccent (san msg) <> seg RoleChromeMuted " · ") fullItems compactItems
  | otherwise =
      fitFooterStyled cols prefix fullItems compactItems
 where
  cols = max 1 (vsCols st)
  isLeaf = vsActivePane st == PaneInspector && isLeafFocus rep st
  prefix
    | isLeaf = seg RoleDiagAdvice "[end]  "
    | vsBuildCompleted st = seg RoleChromeAccent "[finished]  "
    | otherwise = []
  hasEdit = case vsFocus st of
    FnSource{} -> True
    FnDiagnostic _ -> True
    FnModule _ _ -> True
    _ -> False
  keyHint k lbl = seg RoleChromeAccent k <> seg RoleChromeMuted lbl
  fullItems =
    [keyHint "↑↓" " move", keyHint "Tab" " pane", keyHint "Enter" " drill", keyHint "Esc" " back"]
      <> [keyHint "Space" " fold" | vsActivePane st == PaneTree, FnUnit _ <- [vsFocus st]]
      <> [keyHint "e" " edit" | hasEdit]
      <> [keyHint "n" " err", keyHint "g" " graph", keyHint "c" " path", keyHint "d" " diag", keyHint "h" " hist", keyHint "/" " find", keyHint "f" " fail", keyHint "q" " quit"]
  compactItems =
    [seg RoleChromeAccent "↑↓", keyHint "Tab" " pane", keyHint "↵" " in", keyHint "←" " back"]
      <> [keyHint "e" " edit" | hasEdit]
      <> [keyHint "n" " err", keyHint "g" " graph", keyHint "c" " path", keyHint "d" " diag", keyHint "h" " hist", keyHint "/" " find", keyHint "f" " fail", keyHint "q" " quit"]

fitFooterStyled :: Int -> StyledLine -> [StyledLine] -> [StyledLine] -> StyledLine
fitFooterStyled cols prefix fullItems compactItems
  | lineWidth fullLine <= cols = fullLine
  | lineWidth compactLine <= cols = compactLine
  | otherwise = packFitting prefix compactItems
 where
  lineWidth = sum . map (visibleWidth . snd)
  sep = seg RoleChromeMuted "  "
  joinItems [] = []
  joinItems [x] = x
  joinItems (x : xs) = x <> sep <> joinItems xs
  fullLine = prefix <> joinItems fullItems
  compactLine = prefix <> joinItems compactItems
  packFitting pfx items =
    case reverse items of
      [] -> truncateStyledToCols cols pfx
      (quitTok : revRest) ->
        let budget = cols - lineWidth pfx
            -- Keep earlier navigation hints greedily, always reserving space for quit.
            pick [] acc = acc
            pick (it : rest) acc =
              let cand = acc <> [it]
                  candLine = joinItems (cand <> [quitTok])
               in if lineWidth candLine <= budget
                    then pick rest cand
                    else pick rest acc
            chosen = pick (reverse revRest) []
            rendered = pfx <> joinItems (chosen <> [quitTok])
         in if lineWidth rendered <= cols
              then rendered
              else truncateStyledToCols cols quitTok
