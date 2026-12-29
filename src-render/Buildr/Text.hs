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
  ) where

import Buildr.Analytics
  ( BuildCountsReport (..)
  , BuildReport (..)
  , CriticalPathReport (..)
  , CriticalPathStep (..)
  , DiagnosticGroup (..)
  , ModuleReport (..)
  , SlowestModuleReport (..)
  , SourceExcerpt (..)
  , UnitReport (..)
  , formatAllocBytes
  , formatMsPrecise
  , ghcCode
  , moduleStateGlyph
  , moduleStateLabel
  )
import Buildr.Caps (TerminalCaps (tcGlyphSet))
import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , ModuleName (..)
  , PackageName (..)
  , SourceSpan (..)
  , UnitId (..)
  )
import Buildr.Grammar (asciiChromeFor)
import Buildr.Model (BuildFinality (..))
import Buildr.Terminal.Sanitize (SanitizePolicy (StripAll), sanitize, unSafeText)
import Data.Text (Text)
import Data.Text qualified as T

san :: Text -> Text
san = unSafeText . sanitize StripAll

-- | Renders a complete, honest, sanitized plain-text report from 'BuildReport'.
renderBuildReportText :: TerminalCaps -> BuildReport -> Text
renderBuildReportText caps rep =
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
  outcomeWord = case brFinality rep of
    FinalRunning -> "◐ BUILDING"
    FinalSuccess -> "● SUCCESS"
    FinalFailure -> "✖ FAILED"
    FinalCancelled -> "⊘ CANCELLED"
    FinalInterrupted -> "◌ INTERRUPTED"
    FinalBuildrError -> "✖ BUILDR ERROR"
  wallTxt = maybe "—" (\ms -> formatMsPrecise ms <> if brWallIsLive rep then " elapsed" else "") (brWallMs rep)
  metaParts =
    [ maybe "" (\v -> "GHC " <> san v) (brGhcVersion rep)
    , maybe "" san (brProfile rep)
    , T.pack (show (brTotalSlots rep)) <> " jobs"
    ]
  metaLine = T.intercalate " · " (filter (not . T.null) metaParts)
  headerLines =
    [ "buildr  " <> outcomeWord <> "   " <> wallTxt <> if T.null metaLine then "" else "   " <> metaLine
    ]
      <> maybe [] (\cmp -> ["  " <> san cmp]) (brComparisonLine rep)

  c = brCounts rep
  countsLines =
    [ "Counts: "
        <> T.pack (show (bcTotal c))
        <> " total = "
        <> T.pack (show (bcCompiled c))
        <> " compiled · "
        <> T.pack (show (bcUpToDate c))
        <> " up to date · "
        <> T.pack (show (bcFailed c))
        <> " failed · "
        <> T.pack (show (bcBlocked c))
        <> " blocked · "
        <> T.pack (show (bcInterrupted c))
        <> " interrupted · "
        <> T.pack (show (bcNotReached c))
        <> " not reached"
        <> (if bcCompiling c > 0 then " · " <> T.pack (show (bcCompiling c)) <> " compiling" else "")
        <> (if bcPending c > 0 then " · " <> T.pack (show (bcPending c)) <> " waiting" else "")
    ]

  critLine = case brCriticalPath rep of
    CprEmpty -> "Critical path: —"
    CprCyclic cyc ->
      "Critical path: cycle detected (" <> T.pack (show (length cyc)) <> " modules)"
    CprSingle step partial ->
      "Critical path: "
        <> formatMsPrecise (cpsWallMs step)
        <> "   "
        <> san (unModuleName (cpsModule step))
        <> if partial then " (partial graph)" else ""
    CprChain steps totalMs partial dropped ->
      "Critical path: "
        <> formatMsPrecise totalMs
        <> "   "
        <> T.intercalate " → " (map (san . unModuleName . cpsModule) steps)
        <> (if partial then " (partial graph)" else "")
        <> (if dropped > 0 then " (" <> T.pack (show dropped) <> " invalid edge(s) ignored)" else "")

  slowLine = case brSlowestModule rep of
    Nothing -> "Slowest: —"
    Just sm ->
      "Slowest: "
        <> san (unUnitId (smUnit sm))
        <> ":"
        <> san (unModuleName (smModule sm))
        <> " "
        <> formatMsPrecise (smWallMs sm)
        <> maybe "" (\p -> " (phase work " <> formatMsPrecise p <> ")") (smPhaseWorkMs sm)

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
        sev = case diagSeverity p of
          SeverityError -> "✖ error"
          SeverityWarning -> "▲ warning"
          SeverityInfo -> "ℹ info"
        codeTxt = maybe "" (\cd -> " [" <> ghcCode cd <> "]") (diagCode p)
        repTxt = if dgRepeatCount g > 1 then " (×" <> T.pack (show (dgRepeatCount g)) <> ")" else ""
        unitTxt = maybe "" (\u -> "   " <> san (unUnitId u)) (dgUnit g)
        sp = diagSpan p
        loc =
          if null (spanFile sp)
            then "  <no source location>"
            else
              "  "
                <> san (T.pack (spanFile sp))
                <> ":"
                <> T.pack (show (spanStartLine sp))
                <> ":"
                <> T.pack (show (spanStartCol sp))
        excLines = maybe [] (renderExcerpt sp) (dgExcerpt g)
        msgLines = map (\l -> "  " <> san l) (diagMessage p)
        hintLines =
          if null (diagHints p)
            then []
            else "  Hints:" : map (\l -> "    " <> san l) (diagHints p)
     in (sev <> codeTxt <> repTxt <> unitTxt) : loc : excLines <> msgLines <> hintLines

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
      else "" : "Linking:" : map (\(u, tgt) -> "  " <> san (unUnitId u) <> " → " <> san tgt) (brLinking rep)

  cabalLogLines =
    if null (brCabalLogs rep)
      then []
      else "" : "Cabal output:" : map (\l -> "  " <> san l) (brCabalLogs rep)

  anomalyLines =
    let items =
          brAnomalies rep
            <> [ "ambiguous unit reference: " <> san (unUnitId u) <> " (×" <> T.pack (show n) <> ")"
               | (u, n) <- brUnresolvedUnits rep
               ]
     in if null items
          then []
          else "" : "Notes / anomalies:" : map (\a -> "  • " <> san a) items
