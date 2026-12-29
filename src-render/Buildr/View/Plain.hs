-- |
-- Module      : Buildr.View.Plain
-- Description : Plain, CI (GitHub Actions), and Linear (screen-reader) view renderers.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.View.Plain
  ( renderPlainView
  , renderPlainViewWithSet
  , renderPlainViewCi
  , renderLinearView
  ) where

import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (SeverityError)
  , ModuleName (..)
  , PackageName (..)
  , SourceSpan (..)
  , UnitId (..)
  , spanKnown
  )
import Buildr.Grammar (GlyphSet (GlyphRichUnicode), stateGlyph, stateGlyphForSet, stateName)
import Buildr.Model
  ( BuildModel (bmDiagnostics, bmUnits)
  , ModuleInfo (miName, miStatus)
  , UnitInfo (uiId, uiModules, uiPackage)
  , countModulesByStatus
  )
import Buildr.Render.Diagnostic (formatDiagnostic)
import Buildr.Terminal.Sanitize (SanitizePolicy (StripAll), sanitize, unSafeText)
import Buildr.View.Common (statusToVisual)
import Data.Map.Strict qualified as Map (elems, findWithDefault)
import Data.Text (Text)
import Data.Text qualified as T (concat, intercalate, pack, replace, singleton, unlines)

-- | Renders the Plain / CI view suitable for non-interactive log files.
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
            modLines =
              map
                ( \m ->
                    "  "
                      <> stateGlyphForSet gs (statusToVisual (miStatus m))
                      <> " "
                      <> san (unModuleName (miName m))
                      <> " ("
                      <> stateName (statusToVisual (miStatus m))
                      <> ")"
                )
                mods
         in "Unit " <> san (unUnitId (uiId u)) <> ":\n" <> T.unlines modLines
      diags = bmDiagnostics model
      diagSection =
        if null diags
          then ""
          else "\n--- Diagnostics ---\n" <> T.concat (map (unSafeText . sanitize StripAll . formatDiagnostic) (reverse diags))
   in T.concat (map renderUnitPlain units) <> diagSection

-- | Renders the Plain view tailored for GitHub Actions with collapsible groups and annotations.
renderPlainViewCi :: BuildModel -> Text
renderPlainViewCi model =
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
                      <> T.singleton (stateGlyph (statusToVisual (miStatus m)))
                      <> " "
                      <> sanLine (unModuleName (miName m))
                      <> " ("
                      <> stateName (statusToVisual (miStatus m))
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
      diags = bmDiagnostics model
      renderDiagCi d =
        let sp = diagSpan d
            file = escapeGhaProp (T.pack (spanFile sp))
            line = spanStartLine sp
            col = spanStartCol sp
            cmd = if diagSeverity d == SeverityError then "::error " else "::warning "
            -- GitHub accepts an annotation without a location; never invent one
            loc =
              if spanKnown sp
                then "file=" <> file <> ",line=" <> T.pack (show line) <> ",col=" <> T.pack (show col) <> "::"
                else "::"
            msg = escapeGhaMsg (T.intercalate " " (diagMessage d))
         in cmd <> loc <> msg <> "\n"
      diagSection =
        if null diags
          then ""
          else T.concat (map renderDiagCi (reverse diags))
   in T.concat (map renderUnitCi units) <> diagSection

-- | Renders the Linear accessible view designed for screen readers.
renderLinearView :: BuildModel -> Text
renderLinearView model =
  let counts = countModulesByStatus model
      doneCount = Map.findWithDefault 0 "done" counts
      totalMods = sum (Map.elems counts)
      pct = if totalMods > 0 then (doneCount * 100) `div` totalMods else 0
   in "Build progress is at "
        <> T.pack (show pct)
        <> " percent. "
        <> T.pack (show doneCount)
        <> " of "
        <> T.pack (show totalMods)
        <> " modules compiled."
