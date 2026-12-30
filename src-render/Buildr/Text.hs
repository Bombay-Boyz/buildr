-- |
-- Module      : Buildr.Text
-- Description : Non-interactive text serialisation of a single BuildReport.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Used for @--no-wait@, non-TTY runs, and redirected output. Reads exclusively
-- from 'Buildr.Analytics.BuildReport' so counts, timings, slowest module,
-- critical path, and diagnostics always agree with the interactive UI.
-- Every untrusted field is sanitized via 'Buildr.Terminal.Sanitize'.
module Buildr.Text
  ( renderBuildReportText
  , renderBuildReportTextWithTheme
  , isNoOpBuild
  , renderNoOpLine
  , renderSummaryBlock
  , renderSummaryBlockWithCaps
  , renderGithubActionsAnnotations
  ) where

import Buildr.Analytics
  ( AnalyticsOptions (aoWallNs)
  , BuildCountsReport (..)
  , BuildReport (..)
  , CriticalPathReport (..)
  , CriticalPathStep (..)
  , DiagnosticGroup (..)
  , ModuleReport (..)
  , SlowestModuleReport (..)
  , SourceExcerpt (..)
  , UnitReport (..)
  , buildReport
  , defaultAnalyticsOptions
  , formatAllocBytes
  , formatMsPrecise
  , ghcCode
  , moduleStateGlyph
  , moduleStateLabel
  )
import Buildr.Caps (TerminalCaps (tcColorDepth, tcGlyphSet), defaultCaps)
import Buildr.Event
  ( BuildOutcome (BuildSuccess)
  , DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , ModuleName (..)
  , PackageName (..)
  , SourceSpan (..)
  , UnitId (..)
  , spanKnown
  , spanLocation
  )
import Buildr.Grammar (asciiChromeFor, asciiFor, renderSegmentedBarWithSet)
import Buildr.Model
  ( BuildFinality (..)
  , BuildModel (bmDiagnostics, bmStoreLogs, bmUnits)
  , ModuleInfo (miName, miStatus)
  , ModuleStatus (ModFailed, ModPending)
  , UnitInfo (uiId, uiModules, uiPackage)
  , bmOutcome
  )
import Buildr.Terminal.Sanitize (SanitizePolicy (StripAll), sanitize, unSafeText)
import Buildr.Theme
  ( ColorDepth (DepthMonochrome)
  , SemanticRole (..)
  , Theme (themeName)
  , rasikaTheme
  , renderColorByDepth
  , themeColorOf
  )
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

san :: Text -> Text
san = unSafeText . sanitize StripAll

-- | Renders a complete, honest, sanitized plain-text report from 'BuildReport'
-- (zero ANSI escapes; suitable for pipes, logs, and deterministic snapshots).
renderBuildReportText :: TerminalCaps -> BuildReport -> Text
renderBuildReportText caps = renderBuildReportTextWithTheme caps rasikaTheme{themeName = "plain"}

-- | Renders a complete, honest, sanitized report from 'BuildReport', applying
-- ANSI colours from 'Theme' according to @tcColorDepth caps@ (monochrome or
-- @plain@ theme emits zero ANSI escapes).
renderBuildReportTextWithTheme :: TerminalCaps -> Theme -> BuildReport -> Text
renderBuildReportTextWithTheme caps theme rep =
  asciiChromeFor (tcGlyphSet caps)
    $ T.unlines
    $ headerLines
      <> countsLines
      <> analyticsLines
      <> unitLines
      <> diagLines
      <> linkLines
      <> cabalLogLines
      <> anomalyLines
 where
  useColor = themeName theme /= "plain" && tcColorDepth caps /= DepthMonochrome
  paint role txt
    | not useColor || T.null txt = txt
    | otherwise =
        let code = renderColorByDepth (tcColorDepth caps) (themeColorOf theme role) role
         in if T.null code then txt else code <> txt <> "\ESC[0m"
  (outcomeRole, outcomeWord) = case brFinality rep of
    FinalRunning -> (RoleStateCompiling, "◐ BUILDING")
    FinalSuccess -> (RoleStateDone, "● SUCCESS")
    FinalFailure -> (RoleStateFailed, "✖ FAILED")
    FinalCancelled -> (RoleStateBlocked, "⊘ CANCELLED")
    FinalInterrupted -> (RoleStateOverrun, "◌ INTERRUPTED")
    FinalBuildrError -> (RoleStateFailed, "✖ BUILDR ERROR")
  wallTxt = maybe "—" (\ms -> formatMsPrecise ms <> if brWallIsLive rep then " elapsed" else "") (brWallMs rep)
  metaParts =
    [ maybe "" (\v -> "GHC " <> san v) (brGhcVersion rep)
    , maybe "" san (brProfile rep)
    , T.pack (show (brTotalSlots rep)) <> " jobs"
    ]
  metaLine = T.intercalate " · " (filter (not . T.null) metaParts)
  headerLines =
    [ paint RoleChromeTextStrong "buildr  "
        <> paint outcomeRole outcomeWord
        <> paint RoleChromeTextStrong ("   " <> wallTxt)
        <> if T.null metaLine then "" else paint RoleChromeMuted ("   " <> metaLine)
    ]
      <> maybe [] (\cmp -> [paint RoleChromeMuted ("  " <> san cmp)]) (brComparisonLine rep)

  c = brCounts rep
  countsLines =
    [ paint RoleChromeMuted "Counts: "
        <> paint RoleChromeText (T.pack (show (bcTotal c)) <> " total = ")
        <> paint (if bcCompiled c > 0 then RoleStateDone else RoleChromeMuted) (T.pack (show (bcCompiled c)) <> " compiled")
        <> paint RoleChromeMuted (" · " <> T.pack (show (bcUpToDate c)) <> " up to date · ")
        <> paint (if bcFailed c > 0 then RoleStateFailed else RoleChromeMuted) (T.pack (show (bcFailed c)) <> " failed")
        <> paint RoleChromeMuted " · "
        <> paint (if bcBlocked c > 0 then RoleStateBlocked else RoleChromeMuted) (T.pack (show (bcBlocked c)) <> " blocked")
        <> paint (if bcInterrupted c > 0 then RoleStateOverrun else RoleChromeMuted) (" · " <> T.pack (show (bcInterrupted c)) <> " interrupted")
        <> paint RoleChromeMuted (" · " <> T.pack (show (bcNotReached c)) <> " not reached")
        <> (if bcCompiling c > 0 then paint RoleStateCompiling (" · " <> T.pack (show (bcCompiling c)) <> " compiling") else "")
        <> (if bcPending c > 0 then paint RoleChromeMuted (" · " <> T.pack (show (bcPending c)) <> " waiting") else "")
    ]

  critLine = case brCriticalPath rep of
    CprEmpty -> paint RoleChromeMuted "Critical path: —"
    CprCyclic cyc ->
      paint RoleDiagWarning ("Critical path: cycle detected (" <> T.pack (show (length cyc)) <> " modules)")
    CprSingle step partial ->
      paint RoleChromeAccent "Critical path: "
        <> paint RoleChromeTextStrong (formatMsPrecise (cpsWallMs step))
        <> "   "
        <> paint RoleDiagFilename (san (unModuleName (cpsModule step)))
        <> if partial then paint RoleChromeMuted " (partial graph)" else ""
    CprChain steps totalMs partial dropped ->
      paint RoleChromeAccent "Critical path: "
        <> paint RoleChromeTextStrong (formatMsPrecise totalMs)
        <> "   "
        <> paint RoleDiagFilename (T.intercalate " → " (map (san . unModuleName . cpsModule) steps))
        <> (if partial then paint RoleChromeMuted " (partial graph)" else "")
        <> (if dropped > 0 then paint RoleChromeMuted (" (" <> T.pack (show dropped) <> " invalid edge(s) ignored)") else "")

  slowLine = case brSlowestModule rep of
    Nothing -> paint RoleChromeMuted "Slowest: —"
    Just sm ->
      paint RoleChromeMuted "Slowest: "
        <> paint RoleChromeText (san (unUnitId (smUnit sm)) <> ":" <> san (unModuleName (smModule sm)) <> " ")
        <> paint RoleDiagFilename (formatMsPrecise (smWallMs sm))
        <> maybe "" (\p -> paint RoleChromeMuted (" (phase work " <> formatMsPrecise p <> ")")) (smPhaseWorkMs sm)

  analyticsLines = [critLine, slowLine]

  unitLines =
    if null (brUnits rep)
      then []
      else "" : concatMap renderUnit (brUnits rep)

  renderUnit u =
    let comp = maybe "" (\k -> " · " <> san k) (urComponent u)
        ver = maybe "" (\v -> "-" <> san v) (urVersion u)
        w = maybe "—" formatMsPrecise (urWallMs u)
        headLn = san (unPackageName (urPackage u)) <> ver <> comp <> "   " <> w
        reasonLn = maybe [] (\r -> ["  rebuild reason: " <> san r]) (urRebuildReason u)
        modLns = map renderMod (urModules u)
     in headLn : reasonLn <> modLns

  renderMod mr =
    let mark = if mrOnCriticalPath mr then "▎" else " "
        glyph = moduleStateGlyph (mrState mr)
        lbl = san (moduleStateLabel (mrState mr))
        w = maybe "—" (\ms -> formatMsPrecise ms <> if mrWallIsLive mr then " elapsed" else "") (mrWallMs mr)
        pw = maybe "" (\ms -> "  phase " <> formatMsPrecise ms) (mrPhaseWorkMs mr)
        al = maybe "" (\b -> "  alloc " <> formatAllocBytes b) (mrAllocBytes mr)
     in "  " <> mark <> glyph <> " " <> san (unModuleName (mrName mr)) <> "  " <> lbl <> "  " <> w <> pw <> al

  diagLines =
    if null (brDiagnostics rep)
      then []
      else "" : concatMap renderDiag (brDiagnostics rep)

  renderDiag g =
    let p = dgPayload g
        (sevRole, sev) = case diagSeverity p of
          SeverityError -> (RoleDiagError, "✖ error")
          SeverityWarning -> (RoleDiagWarning, "▲ warning")
          SeverityInfo -> (RoleDiagAdvice, "ℹ info")
        codeTxt = maybe "" (\cd -> paint RoleDiagCode (" [" <> ghcCode cd <> "]")) (diagCode p)
        repTxt = if dgRepeatCount g > 1 then paint RoleChromeMuted (" (×" <> T.pack (show (dgRepeatCount g)) <> ")") else ""
        unitTxt = maybe "" (\u -> paint RoleChromeMuted ("   " <> san (unUnitId u))) (dgUnit g)
        sp = diagSpan p
        loc =
          if null (spanFile sp)
            then paint RoleChromeMuted "  <no source location>"
            else
              paint
                RoleDiagFilename
                ( "  "
                    <> san (T.pack (spanFile sp))
                    <> ":"
                    <> T.pack (show (spanStartLine sp))
                    <> ":"
                    <> T.pack (show (spanStartCol sp))
                )
        excLines = maybe [] (renderExcerpt sp) (dgExcerpt g)
        msgLines = map (\l -> "  " <> san l) (diagMessage p)
        hintLines =
          if null (diagHints p)
            then []
            else paint RoleDiagHelp "  Hints:" : map (\l -> "    " <> san l) (diagHints p)
     in (paint sevRole sev <> codeTxt <> repTxt <> unitTxt) : loc : excLines <> msgLines <> hintLines

  renderExcerpt sp ex = case seError ex of
    Just err -> ["  (source excerpt unavailable: " <> san err <> ")"]
    Nothing ->
      "  Source excerpt (added by buildr):"
        : concatMap (formatExcerptLine sp) (seLines ex)

  formatExcerptLine sp (lnNo, txt) =
    let lnTxt = T.justifyRight 4 ' ' (T.pack (show lnNo))
        base = "  " <> lnTxt <> " │ " <> san txt
        showCarets = lnNo == spanStartLine sp && spanStartCol sp > 0
        col = max 1 (spanStartCol sp)
        width =
          if spanEndLine sp == lnNo && spanEndCol sp > col
            then spanEndCol sp - col
            else 1
        caretLine = "       │ " <> T.replicate (col - 1) " " <> T.replicate width "^"
     in if showCarets then [base, caretLine] else [base]

  linkLines =
    if null (brLinking rep)
      then []
      else "" : paint RoleChromeAccent "Linking:" : map (\(u, tgt) -> paint RoleChromeText ("  " <> san (unUnitId u)) <> paint RoleChromeMuted " → " <> paint RoleDiagFilename (san tgt)) (brLinking rep)

  cabalLogLines =
    if null (brCabalLogs rep)
      then []
      else "" : paint RoleChromeAccent "Cabal output:" : map (\l -> paint RoleChromeMuted ("  " <> san l)) (brCabalLogs rep)

  anomalyLines =
    let items =
          brAnomalies rep
            <> [ "ambiguous unit reference: " <> san (unUnitId u) <> " (×" <> T.pack (show n) <> ")"
               | (u, n) <- brUnresolvedUnits rep
               ]
     in if null items
          then []
          else "" : paint RoleDiagWarning "Notes / anomalies:" : map (\a -> paint RoleDiagWarning "  • " <> paint RoleChromeText (san a)) items

-- | True when a build succeeded with zero diagnostics and no modules had to compile.
isNoOpBuild :: BuildModel -> Bool
isNoOpBuild m =
  bmOutcome m == Just BuildSuccess
    && null (bmDiagnostics m)
    && all (\mi -> miStatus mi == ModPending) [mi | u <- Map.elems (bmUnits m), mi <- Map.elems (uiModules u)]

-- | Single-line summary for no-op builds: @buildr: up to date · N modules · T@.
renderNoOpLine :: TerminalCaps -> Bool -> BuildModel -> Int64 -> Text
renderNoOpLine caps prevFailed m wallNs =
  let nMods = sum [Map.size (uiModules u) | u <- Map.elems (bmUnits m)]
      ms = max 0 (wallNs `div` 1_000_000)
      durTxt = formatMsPrecise ms
      parts =
        ["buildr: up to date"]
          <> [T.pack (show nMods) <> (if nMods == 1 then " module" else " modules") | nMods > 0]
          <> [durTxt]
          <> ["was failing" | prevFailed]
   in asciiChromeFor (tcGlyphSet caps) (T.intercalate " · " parts) <> "\n"

-- | Renders a concise summary block using default capabilities and the Rasika theme.
renderSummaryBlock :: BuildModel -> Int64 -> Text
renderSummaryBlock = renderSummaryBlockWithCaps defaultCaps rasikaTheme

-- | Renders a summary block derived directly from 'BuildReport' so counts,
-- timings, slowest module, critical path, and diagnostics agree with the live UI.
renderSummaryBlockWithCaps :: TerminalCaps -> Theme -> BuildModel -> Int64 -> Text
renderSummaryBlockWithCaps caps theme model wallNs =
  let useColor = themeName theme /= "plain" && tcColorDepth caps /= DepthMonochrome
      paint role txt
        | not useColor || T.null txt = txt
        | otherwise =
            let code = renderColorByDepth (tcColorDepth caps) (themeColorOf theme role) role
             in if T.null code then txt else code <> txt <> "\ESC[0m"
      rep = buildReport defaultAnalyticsOptions{aoWallNs = if wallNs > 0 then Just wallNs else Nothing} model
      c = brCounts rep
      barRole
        | bcFailed c > 0 = RoleStateFailed
        | bcBlocked c > 0 = RoleStateBlocked
        | otherwise = RoleStateDone
      bar = paint barRole (renderSegmentedBarWithSet (tcGlyphSet caps) 20 (bcCompiled c + bcUpToDate c) (bcBlocked c) (bcTotal c))
      body = renderBuildReportTextWithTheme caps theme rep
      cancelNote =
        case brFinality rep of
          FinalCancelled -> [paint RoleStateBlocked "Build was cancelled."]
          FinalInterrupted -> [paint RoleStateOverrun "Build was interrupted."]
          _ -> []
      firstErrLine =
        case [p | g <- brDiagnostics rep, let p = dgPayload g, diagSeverity p == SeverityError] of
          (d : _) ->
            let loc = spanLocation (diagSpan d)
                codeTxt = maybe "" (\cd -> " [" <> ghcCode cd <> "]") (diagCode d)
             in [paint RoleDiagError "First error: " <> paint RoleDiagFilename (san loc) <> paint RoleDiagCode codeTxt]
          [] -> []
      failedPkgs =
        [ san (unPackageName (uiPackage u))
        | u <- Map.elems (bmUnits model)
        , any (\mi -> case miStatus mi of ModFailed _ -> True; _ -> False) (Map.elems (uiModules u))
        ]
      nextStepLine =
        case failedPkgs of
          (pkg : _) -> [paint RoleDiagHelp ("Next steps: Run 'buildr build " <> pkg <> " --keep-going'")]
          [] -> []
      storeLogLines =
        concatMap
          ( \(u, (path, ls)) ->
              let header =
                    "--- Cabal Store Failure Log: "
                      <> san (unUnitId u)
                      <> " ("
                      <> san (T.pack path)
                      <> ") [last "
                      <> T.pack (show (length ls))
                      <> " lines] ---"
               in header : map san ls
          )
          (Map.toList (bmStoreLogs model))
      extras = cancelNote <> firstErrLine <> nextStepLine <> storeLogLines
   in asciiFor (tcGlyphSet caps) (T.unlines (bar : T.lines body <> extras))

-- | Renders collapsible GitHub Actions groups and percent-encoded annotations.
renderGithubActionsAnnotations :: BuildModel -> Text
renderGithubActionsAnnotations model =
  let sanLine = T.replace "\n" " " . unSafeText . sanitize StripAll
      escapeGhaMsg =
        T.replace "%" "%25"
          . T.replace "\r" "%0D"
          . T.replace "\n" "%0A"
          . sanLine
      escapeGhaProp =
        T.replace ":" "%3A"
          . T.replace "," "%2C"
          . escapeGhaMsg
      units = Map.elems (bmUnits model)
      renderUnitCi u =
        let mods = Map.elems (uiModules u)
            modLines =
              map
                ( \m ->
                    "  "
                      <> sanLine (unModuleName (miName m))
                      <> " ("
                      <> (case miStatus m of ModPending -> "waiting"; ModFailed _ -> "failed"; _ -> "done")
                      <> ")"
                )
                mods
         in "::group::Unit "
              <> sanLine (unPackageName (uiPackage u))
              <> " ("
              <> sanLine (unUnitId (uiId u))
              <> ")\n"
              <> T.unlines modLines
              <> "::endgroup::\n"
      renderDiagCi d =
        let sp = diagSpan d
            file = escapeGhaProp (T.pack (spanFile sp))
            cmd = if diagSeverity d == SeverityError then "::error " else "::warning "
            loc =
              if spanKnown sp
                then "file=" <> file <> ",line=" <> T.pack (show (spanStartLine sp)) <> ",col=" <> T.pack (show (spanStartCol sp)) <> "::"
                else "::"
            msg = escapeGhaMsg (T.intercalate " " (diagMessage d))
         in cmd <> loc <> msg <> "\n"
      diagSection =
        if null (bmDiagnostics model)
          then ""
          else T.concat (map renderDiagCi (reverse (bmDiagnostics model)))
   in T.concat (map renderUnitCi units) <> diagSection
