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
  , renderUnifiedFrame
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
import Buildr.View.State
  ( FocusNode (..)
  , TreeRow (..)
  , ViewState (..)
  , visibleTreeRows
  )
import Buildr.Width (truncateToCols, visibleWidth)
import Data.Int (Int64)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

san :: Text -> Text
san = unSafeText . sanitize StripAll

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
  let sideBySide = vsCols st >= 100
      header = renderHeader rep st
      tree = renderTree rep st
      inspector = renderInspector rep st
      footer = renderFooter st
   in ViewFrame
        { vfHeader = header
        , vfTree = tree
        , vfInspector = inspector
        , vfFooter = footer
        , vfSideBySide = sideBySide
        }

renderHeader :: BuildReport -> ViewState -> [Text]
renderHeader rep st =
  let outcomeTxt = case brFinality rep of
        FinalRunning -> "◐ BUILDING"
        FinalSuccess -> "● SUCCESS"
        FinalFailure -> "✖ FAILED"
        FinalCancelled -> "⊘ CANCELLED"
        FinalInterrupted -> "◌ INTERRUPTED"
        FinalBuildrError -> "✖ BUILDR ERROR"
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
      trendTxt =
        if T.null spark
          then "trend —"
          else "trend " <> spark <> " (" <> T.pack (show (length (filter (> 0) (brBuildHistoryMs rep)))) <> " builds)"
      line1 =
        "buildr  "
          <> outcomeTxt
          <> "   "
          <> wallTxt
          <> "   "
          <> T.intercalate " · " metaParts
          <> "   "
          <> trendTxt
      c = brCounts rep
      barW = max 12 (min 36 (vsCols st `div` 3))
      doneN = bcCompiled c + bcUpToDate c
      bar = renderCountBar barW (bcTotal c) doneN (bcFailed c) (bcBlocked c + bcInterrupted c)
      line2 =
        bar
          <> "  "
          <> T.pack (show (bcCompiled c))
          <> " compiled · "
          <> T.pack (show (bcUpToDate c))
          <> " up to date · "
          <> T.pack (show (bcFailed c))
          <> " failed · "
          <> T.pack (show (bcBlocked c))
          <> " blocked"
          <> (if bcInterrupted c > 0 then " · " <> T.pack (show (bcInterrupted c)) <> " interrupted" else "")
          <> (if bcNotReached c > 0 then " · " <> T.pack (show (bcNotReached c)) <> " not reached" else "")
      critTxt = case brCriticalPath rep of
        CprEmpty -> "Critical path —"
        CprCyclic cyc -> "Critical path cycle (" <> T.pack (show (length cyc)) <> ")"
        CprSingle s partial ->
          "Critical path "
            <> formatMsPrecise (cpsWallMs s)
            <> "  "
            <> san (unModuleName (cpsModule s))
            <> (if partial then " (partial)" else "")
        CprChain steps totalMs partial _ ->
          "Critical path "
            <> formatMsPrecise totalMs
            <> "  "
            <> T.intercalate " → " (map (san . unModuleName . cpsModule) (take 5 steps))
            <> (if length steps > 5 then " → …" else "")
            <> (if partial then " (partial)" else "")
      slowTxt = case brSlowestModule rep of
        Nothing -> "Slowest —"
        Just sm ->
          "Slowest "
            <> san (unUnitId (smUnit sm))
            <> ":"
            <> san (unModuleName (smModule sm))
            <> " "
            <> formatMsPrecise (smWallMs sm)
      line3 = critTxt <> "   " <> slowTxt
   in map (truncateToCols (vsCols st)) [line1, line2, line3]

renderCountBar :: Int -> Int -> Int -> Int -> Int -> Text
renderCountBar w total doneN failedN haltedN
  | total <= 0 = T.replicate w "╌"
  | otherwise =
      let seg n = max 0 (min w ((n * w) `div` total))
          d = seg doneN
          f = min (w - d) (seg failedN)
          h = min (w - d - f) (seg haltedN)
          remW = max 0 (w - d - f - h)
       in T.replicate d "━" <> T.replicate f "✖" <> T.replicate h "░" <> T.replicate remW "╌"

renderTree :: BuildReport -> ViewState -> [(FocusNode, Text, Bool)]
renderTree rep st =
  let unitMap = Map.fromList [(urId u, u) | u <- brUnits rep]
      rows = visibleTreeRows rep st
   in map (renderRow unitMap) rows
 where
  renderRow unitMap = \case
    TrUnit uid ->
      let label = case Map.lookup uid unitMap of
            Nothing -> san (unUnitId uid)
            Just u ->
              let expGlyph = if Set.member uid (vsExpandedUnits st) then "▾ " else "▸ "
                  comp = maybe "" (\k -> " · " <> san k) (urComponent u)
                  w = maybe "—" formatMsPrecise (urWallMs u)
                  stGlyph = unitStatusGlyph u
               in expGlyph <> san (unPackageName (urPackage u)) <> comp <> "  " <> stGlyph <> " " <> w
          focused = vsFocus st == FnUnit uid
       in (FnUnit uid, label, focused)
    TrModule uid mn ->
      let mInfo = do
            u <- Map.lookup uid unitMap
            find (\m -> mrName m == mn) (urModules u)
          label = case mInfo of
            Nothing -> "  " <> san (unModuleName mn)
            Just mr ->
              let mark = if mrOnCriticalPath mr then "▎" else " "
                  glyph = moduleStateGlyph (mrState mr)
                  w = maybe "—" (\ms -> formatMsPrecise ms <> if mrWallIsLive mr then "*" else "") (mrWallMs mr)
               in "  " <> mark <> glyph <> " " <> san (unModuleName mn) <> "  " <> w
          focused = vsFocus st == FnModule uid mn
       in (FnModule uid mn, label, focused)

unitStatusGlyph :: UnitReport -> Text
unitStatusGlyph u
  | any (\m -> case mrState m of MsvFailed _ -> True; _ -> False) (urModules u) = "✖"
  | any (\m -> case mrState m of MsvCompiling _ -> True; _ -> False) (urModules u) = "◐"
  | all (\m -> case mrState m of MsvCompiled -> True; MsvUpToDate -> True; MsvSkipped _ -> True; _ -> False) (urModules u)
      && not (null (urModules u)) =
      "●"
  | any (\m -> case mrState m of MsvBlocked _ -> True; _ -> False) (urModules u) = "⊘"
  | otherwise = "○"

renderInspector :: BuildReport -> ViewState -> [Text]
renderInspector rep st = case vsFocus st of
  FnBuild -> renderBuildOverview rep
  FnCriticalPath -> renderCriticalPathInspector rep
  FnDiagnostics -> renderDiagnosticsList rep st
  FnHistory -> renderHistoryInspector rep
  FnUnit uid -> renderUnitInspector rep uid
  FnModule uid mn -> renderModuleInspector rep uid mn
  FnPhase uid mn ph -> renderPhaseInspector rep uid mn ph
  FnDiagnostic dId -> renderDiagnosticInspector rep dId
  FnSource uid mn dId -> renderSourceInspector rep uid mn dId

renderBuildOverview :: BuildReport -> [Text]
renderBuildOverview rep =
  [ "Build overview"
  , "Errors " <> T.pack (show (brErrorCount rep)) <> " · Warnings " <> T.pack (show (brWarningCount rep))
  , "Comparison " <> maybe "—" san (brComparisonLine rep)
  , "Usual time "
      <> maybe
        "—"
        (\ms -> formatMsPrecise ms <> " (" <> T.pack (show (brUsualBuildSamples rep)) <> " builds)")
        (brUsualBuildMs rep)
  , "Graph " <> if brGraphComplete rep then "complete (reported)" else "partial (derived preview)"
  ]
    <> ( if null (brPhaseTotals rep)
           then ["Phases —"]
           else "Phases (reported sum)" : map (\p -> "  " <> san (prName p) <> "  " <> formatPhaseTime (prTimeMs p) (prTimeUs p) <> "  " <> formatAllocBytes (prAllocBytes p)) (take 6 (brPhaseTotals rep))
       )
    <> ( if null (brLinking rep)
           then []
           else "" : "Linking" : map (\(u, tgt) -> "  " <> san (unUnitId u) <> " → " <> san tgt) (take 6 (brLinking rep))
       )
    <> ( if null (brCabalLogs rep)
           then []
           else "" : "Cabal output" : map (\l -> "  " <> san l) (take 8 (brCabalLogs rep))
       )

renderCriticalPathInspector :: BuildReport -> [Text]
renderCriticalPathInspector rep = case brCriticalPath rep of
  CprEmpty -> ["Critical path", "No measured modules yet (—)."]
  CprCyclic cyc ->
    "Critical path — cycle detected"
      : map (\(u, m) -> "  " <> san (unUnitId u) <> ":" <> san (unModuleName m)) (take 20 cyc)
  CprSingle s partial ->
    [ "Critical path (single measured module)" <> if partial then " · partial graph" else ""
    , "  " <> san (unUnitId (cpsUnit s)) <> ":" <> san (unModuleName (cpsModule s)) <> "  " <> formatMsPrecise (cpsWallMs s)
    ]
  CprChain steps totalMs partial dropped ->
    [ "Critical path  " <> formatMsPrecise totalMs <> (if partial then " (partial graph)" else "")
    , if dropped > 0 then "Invalid edges ignored: " <> T.pack (show dropped) else "All chain edges measured (estimates excluded)"
    ]
      <> map (\s -> "  → " <> san (unUnitId (cpsUnit s)) <> ":" <> san (unModuleName (cpsModule s)) <> "  " <> formatMsPrecise (cpsWallMs s)) steps

renderDiagnosticsList :: BuildReport -> ViewState -> [Text]
renderDiagnosticsList rep st =
  let ds =
        if vsShowWarnings st
          then brDiagnostics rep
          else filter (\g -> diagSeverity (dgPayload g) /= SeverityWarning) (brDiagnostics rep)
   in if null ds
        then ["Diagnostics", "None recorded."]
        else
          ("Diagnostics (" <> T.pack (show (length ds)) <> ")")
            : map formatDiagSummary ds
 where
  formatDiagSummary g =
    let p = dgPayload g
        sev = case diagSeverity p of SeverityError -> "✖"; SeverityWarning -> "▲"; SeverityInfo -> "ℹ"
        cd = maybe "" (\c -> " [" <> ghcCode c <> "]") (diagCode p)
        firstMsg = case diagMessage p of (x : _) -> san x; [] -> ""
        repTxt = if dgRepeatCount g > 1 then " (×" <> T.pack (show (dgRepeatCount g)) <> ")" else ""
     in "  " <> sev <> cd <> repTxt <> " " <> firstMsg

renderHistoryInspector :: BuildReport -> [Text]
renderHistoryInspector rep =
  let pos = filter (> 0) (brBuildHistoryMs rep)
      spark = renderBuildSparkline pos
   in if length pos < 2
        then ["Build history", "Need at least 2 comparable builds to show trend."]
        else
          [ "Build history (" <> T.pack (show (length pos)) <> " builds)"
          , "Trend  " <> spark
          ]
            <> map (\ms -> "  " <> formatMsPrecise ms) (reverse (take 10 (reverse pos)))

renderUnitInspector :: BuildReport -> UnitId -> [Text]
renderUnitInspector rep uid = case find (\u -> urId u == uid) (brUnits rep) of
  Nothing -> ["Unit", "Not found."]
  Just u ->
    [ san (unPackageName (urPackage u)) <> maybe "" (\v -> "-" <> san v) (urVersion u) <> maybe "" (\k -> " · " <> san k) (urComponent u)
    , "Unit id  " <> san (unUnitId (urId u))
    , "Wall     " <> maybe "—" formatMsPrecise (urWallMs u)
    , "Modules  " <> T.pack (show (length (urModules u)))
    , "Graph    " <> if urGraphComplete u then "complete" else "partial"
    , "Rebuild  " <> maybe "—" san (urRebuildReason u)
    ]
      <> ( if null (urDependencies u)
             then ["Deps     none"]
             else "Deps" : map (\d -> "  " <> san (unUnitId d)) (take 12 (urDependencies u))
         )

renderModuleInspector :: BuildReport -> UnitId -> ModuleName -> [Text]
renderModuleInspector rep uid mn = case findMod rep uid mn of
  Nothing -> ["Module", "Not found."]
  Just mr ->
    let wallTxt = maybe "—" (\ms -> formatMsPrecise ms <> if mrWallIsLive mr then " (elapsed)" else " (observed)") (mrWallMs mr)
        phaseTxt = maybe "—" (\ms -> formatMsPrecise ms <> " (reported)") (mrPhaseWorkMs mr)
        allocTxt = maybe "—" formatAllocBytes (mrAllocBytes mr)
        histSpark = renderBuildSparkline (mrHistoryMs mr)
        histLine =
          if T.null histSpark
            then "History  —"
            else "History  " <> histSpark <> " (" <> T.pack (show (length (mrHistoryMs mr))) <> " runs)"
     in [ san (unModuleName (mrName mr)) <> "   " <> moduleStateGlyph (mrState mr) <> " " <> san (moduleStateLabel (mrState mr))
        , san (unUnitId (mrUnit mr)) <> if null (mrSourcePath mr) then "" else " · " <> san (T.pack (mrSourcePath mr))
        , ""
        , "Wall " <> wallTxt <> "   Phase work " <> phaseTxt <> "   Alloc " <> allocTxt
        , "Last phase  " <> maybe "—" (\p -> "last: " <> san p) (mrLastPhase mr)
        , "Imports " <> T.pack (show (length (mrImports mr))) <> "   Imported by " <> T.pack (show (length (mrImportedBy mr)))
        , "Diagnostics  " <> T.pack (show (length (mrDiagnostics mr))) <> "   Blocks " <> T.pack (show (mrBlocksCount mr)) <> " module(s) (derived)"
        , histLine
        ]
          <> ( if null (mrPhases mr)
                 then ["Phases —"]
                 else "Phases (Enter to inspect)" : map (\p -> "  " <> san (prName p) <> "  " <> formatPhaseTime (prTimeMs p) (prTimeUs p) <> "  " <> formatAllocBytes (prAllocBytes p)) (take 8 (mrPhases mr))
             )
          <> ( if null (mrDiagnostics mr)
                 then []
                 else "" : "Diagnostics" : concatMap renderCompactDiag (take 3 (mrDiagnostics mr))
             )

renderCompactDiag :: DiagnosticGroup -> [Text]
renderCompactDiag g =
  let p = dgPayload g
      sev = case diagSeverity p of SeverityError -> "✖ error"; SeverityWarning -> "▲ warning"; SeverityInfo -> "ℹ info"
      cd = maybe "" (\c -> " [" <> ghcCode c <> "]") (diagCode p)
   in (sev <> cd) : map (\l -> "  " <> san l) (take 4 (diagMessage p))

renderPhaseInspector :: BuildReport -> UnitId -> ModuleName -> Text -> [Text]
renderPhaseInspector rep uid mn phName = case findMod rep uid mn of
  Nothing -> ["Phase", "Module not found."]
  Just mr -> case find (\p -> prName p == phName) (mrPhases mr) of
    Nothing -> ["Phase", "Phase not found."]
    Just pr ->
      [ san (unModuleName mn) <> " › " <> san (prName pr)
      , "Reported time  " <> formatPhaseTime (prTimeMs pr) (prTimeUs pr)
      , "Reported alloc " <> formatAllocBytes (prAllocBytes pr)
      , "Note: GHC timing output does not expose per-function breakdown."
      ]

renderDiagnosticInspector :: BuildReport -> Int -> [Text]
renderDiagnosticInspector rep dId = case find (\g -> dgId g == dId) (brDiagnostics rep) of
  Nothing -> ["Diagnostic", "Not found."]
  Just g ->
    let p = dgPayload g
        sev = case diagSeverity p of SeverityError -> "✖ error"; SeverityWarning -> "▲ warning"; SeverityInfo -> "ℹ info"
        cd = maybe "" (\c -> " [" <> ghcCode c <> "]") (diagCode p)
        repTxt = if dgRepeatCount g > 1 then " (×" <> T.pack (show (dgRepeatCount g)) <> ")" else ""
        sp = diagSpan p
        loc =
          if null (spanFile sp)
            then "<no source location>"
            else san (T.pack (spanFile sp)) <> ":" <> T.pack (show (spanStartLine sp)) <> ":" <> T.pack (show (spanStartCol sp))
        excLines = maybe [] (renderExcerptLines sp) (dgExcerpt g)
     in [sev <> cd <> repTxt, loc, ""]
          <> excLines
          <> map san (diagMessage p)
          <> ( if null (diagHints p)
                 then []
                 else "" : "Hints" : map (\h -> "  " <> san h) (diagHints p)
             )

renderSourceInspector :: BuildReport -> UnitId -> ModuleName -> Int -> [Text]
renderSourceInspector rep _uid _mn = renderDiagnosticInspector rep

renderExcerptLines :: SourceSpan -> SourceExcerpt -> [Text]
renderExcerptLines sp ex = case seError ex of
  Just err -> ["Source excerpt unavailable: " <> san err, ""]
  Nothing ->
    "Source excerpt (added by buildr)"
      : concatMap (fmtLine sp) (seLines ex)
        <> [""]
 where
  fmtLine s (lnNo, txt) =
    let num = T.justifyRight 4 ' ' (T.pack (show lnNo))
        row = num <> " │ " <> san txt
        col = max 1 (spanStartCol s)
        w = if spanEndLine s == lnNo && spanEndCol s > col then spanEndCol s - col else 1
     in if lnNo == spanStartLine s && spanStartCol s > 0
          then [row, "     │ " <> T.replicate (col - 1) " " <> T.replicate w "^"]
          else [row]

findMod :: BuildReport -> UnitId -> ModuleName -> Maybe ModuleReport
findMod rep uid mn = do
  u <- find (\ur -> urId ur == uid) (brUnits rep)
  find (\mr -> mrName mr == mn) (urModules u)

renderFooter :: ViewState -> Text
renderFooter st
  | vsSearchActive st =
      truncateToCols cols ("find: " <> san (vsSearchQuery st) <> "   Enter keep · Esc clear")
  | Just msg <- vsStatusNotice st =
      fitFooter cols (san msg <> " · ") fullItems compactItems
  | otherwise =
      fitFooter cols (if vsBuildCompleted st then "[finished]  " else "") fullItems compactItems
 where
  cols = max 1 (vsCols st)
  hasEdit = case vsFocus st of
    FnSource{} -> True
    FnDiagnostic _ -> True
    FnModule _ _ -> True
    _ -> False
  fullItems =
    ["↑↓ move", "→ open", "← back"]
      <> ["e edit" | hasEdit]
      <> ["n next error", "c critical path", "d diags", "h history", "/ find", "f failed", "q quit"]
  compactItems =
    ["↑↓", "→ open", "← back"]
      <> ["e edit" | hasEdit]
      <> ["n err", "c path", "d diag", "h hist", "/ find", "f fail", "q quit"]

fitFooter :: Int -> Text -> [Text] -> [Text] -> Text
fitFooter cols prefix fullItems compactItems
  | visibleWidth fullLine <= cols = fullLine
  | visibleWidth compactLine <= cols = compactLine
  | otherwise = packFitting prefix compactItems
 where
  joinItems = T.intercalate "  "
  fullLine = prefix <> joinItems fullItems
  compactLine = prefix <> joinItems compactItems
  packFitting pfx items =
    case reverse items of
      [] -> truncateToCols cols pfx
      (quitTok : revRest) ->
        let budget = cols - visibleWidth pfx
            -- Keep earlier navigation hints greedily, always reserving space for quit.
            pick [] acc = acc
            pick (it : rest) acc =
              let cand = acc <> [it]
                  candLine = joinItems (cand <> [quitTok])
               in if visibleWidth candLine <= budget
                    then pick rest cand
                    else pick rest acc
            chosen = pick (reverse revRest) []
            rendered = pfx <> joinItems (chosen <> [quitTok])
         in if visibleWidth rendered <= cols
              then rendered
              else truncateToCols cols (joinItems [quitTok])
