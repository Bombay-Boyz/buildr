-- |
-- Module      : Buildr.Render.Diagnostic
-- Description : Presentation formatting for GHC diagnostics (Classic and Friendly styles).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Keeps human-readable diagnostic presentation separate from the Event Protocol
-- v1 wire types and codec ('Buildr.Event'). All untrusted diagnostic fields
-- pass through 'Buildr.Terminal.Sanitize' ('SgrOnly').
module Buildr.Render.Diagnostic
  ( formatDiagnostic
  , formatDiagnosticWithStyle
  ) where

import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , ErrorStyle (..)
  , spanLocation
  )
import Buildr.Terminal.Sanitize (SanitizePolicy (SgrOnly), sanitize, unSafeText)
import Data.Text (Text)
import Data.Text qualified as T

-- | Formats a GHC diagnostic using 'ErrorClassic' style.
-- Header with clickable location, severity, error code, warning flag, verbatim
-- message lines, and derived documentation links.
formatDiagnostic :: DiagnosticPayload -> Text
formatDiagnostic = formatDiagnosticWithStyle ErrorClassic

-- | Formats a GHC diagnostic using the requested 'ErrorStyle'.
-- The friendly layout rearranges GHC's fields with clear sectioning without
-- ever rewording message content.
formatDiagnosticWithStyle :: ErrorStyle -> DiagnosticPayload -> Text
formatDiagnosticWithStyle ErrorClassic diag =
  let san = unSafeText . sanitize SgrOnly
      span' = diagSpan diag
      loc = san (spanLocation span')
      sevStr = case diagSeverity diag of
        SeverityError -> "error"
        SeverityWarning -> "warning"
        SeverityInfo -> "info"
      codeStr = case diagCode diag of
        Just c -> " [GHC-" <> T.pack (show c) <> "]"
        Nothing -> ""
      flagStr = case diagFlag diag of
        Just f -> " [" <> san f <> "]"
        Nothing -> ""
      header = loc <> ": " <> sevStr <> ":" <> codeStr <> flagStr
      msgLines = map (("    " <>) . san) (diagMessage diag)
      hintLines = map (\h -> "    • Help: " <> san h) (diagHints diag)
      docLine = case diagCode diag of
        Just c -> ["    • Documentation: https://errors.haskell.org/messages/GHC-" <> T.pack (show c) <> " (derived)"]
        Nothing -> []
   in T.unlines ([header] <> msgLines <> hintLines <> docLine)
formatDiagnosticWithStyle ErrorFriendly diag =
  let san = unSafeText . sanitize SgrOnly
      span' = diagSpan diag
      sevStr = case diagSeverity diag of
        SeverityError -> "ERROR"
        SeverityWarning -> "WARNING"
        SeverityInfo -> "INFO"
      codeStr = case diagCode diag of
        Just c -> " [GHC-" <> T.pack (show c) <> "]"
        Nothing -> ""
      flagStr = case diagFlag diag of
        Just f -> " [" <> san f <> "]"
        Nothing -> ""
      header =
        "┌─ "
          <> sevStr
          <> codeStr
          <> flagStr
          <> "\n"
          <> "│  Location: "
          <> san (spanLocation span')
          <> "\n"
          <> "│"
      msgLines = map (("│  " <>) . san) (diagMessage diag)
      hintLines =
        if null (diagHints diag)
          then []
          else "│" : map (\h -> "│  • Suggestion: " <> san h) (diagHints diag)
      docLine = case diagCode diag of
        Just c -> ["│  • Error docs: https://errors.haskell.org/messages/GHC-" <> T.pack (show c) <> " (derived)"]
        Nothing -> []
      footer = "└─────────────────────────────────────────────────────────────"
   in T.unlines ([header] <> msgLines <> hintLines <> docLine <> [footer])
