{-# LANGUAGE CPP #-}
-- |
-- Module      : Buildr.Caps
-- Description : Terminal capabilities, dimensions and VT sequence formatting (pure).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- The terminal's description as values (dimensions, colour depth, glyph set,
-- supported VT features), detection from an environment list, and the pure
-- formatters for OSC 8 links, undercurl, OSC 9;4 progress and diagnostics.
-- The IO that reads the real terminal lives in "Buildr.Terminal".
module Buildr.Caps
  ( TerminalDimensions (..)
  , defaultDimensions
  , effectiveViewMode
  , calculateDynamicBarWidth
  , targetRenderFps
  , renderMinIntervalNs
  , renderMinIntervalMs
  , estimateCpuUsageAtTargetFps
  , TerminalCaps (..)
  , defaultCaps
  , pureDetectColorDepth
  , pureDetectCaps
  , formatOsc8Link
  , formatFileHyperlink
  , formatDocHyperlink
  , formatUndercurl
  , TaskbarState (..)
  , formatOsc9Progress
  , formatDiagnosticWithCaps
  ) where

import Buildr.Editor (pathToFileUri)
import Buildr.Event
    ( DiagnosticPayload(..),
      DiagnosticSeverity(..),
      ErrorStyle(..),
      SourceSpan(..),
      spanKnown,
      spanLocation )
import Buildr.Grammar
    ( asciiFor,
      pureDetectGlyphSet,
      GlyphSet(GlyphRichUnicode),
      ViewMode(ViewZen) )
import Buildr.Terminal.Sanitize ( SanitizePolicy(SgrOnly, StripAll), sanitize, unSafeText )
import Buildr.Theme ( ColorDepth(..) )
import Data.Char ( isDigit, ord )
import Data.List ( isInfixOf )
import Data.Maybe ( fromMaybe )
import Data.Text ( Text )
import Data.Word ( Word64 )
import Text.Read ( readMaybe )
import qualified Data.Text as T ( filter, pack, unlines )

-- | Current terminal row and column count.
data TerminalDimensions = TerminalDimensions
  { tdRows :: !Int
  , tdCols :: !Int
  } deriving stock (Eq, Show)

-- | Sensible fallback terminal geometry (24 rows x 80 columns).
defaultDimensions :: TerminalDimensions
defaultDimensions = TerminalDimensions 24 80

-- | Collapses rendering into the Zen view if terminal height drops below 10 rows (§19).
effectiveViewMode :: ViewMode -> TerminalDimensions -> ViewMode
effectiveViewMode activeMode dims
  | tdRows dims < 10 = ViewZen
  | otherwise        = activeMode

-- | Recalculates progress bar dimensions to match available terminal column width.
calculateDynamicBarWidth :: Int -> Int
calculateDynamicBarWidth cols
  -- VIS-2 slim geometry: with eighth-block glyphs 10 cells already give 80
  -- steps; the reclaimed columns go to module names, phase and memory.
  | cols < 60  = 6
  | cols < 100 = 10
  | cols < 140 = 12
  | otherwise  = 16

-- | Canonical live render frame cap (15 fps per Dashboard Rev 1.2 §14/§19).
targetRenderFps :: Int
targetRenderFps = 15

-- | Minimum nanoseconds between live frame repaints at 'targetRenderFps'.
renderMinIntervalNs :: Word64
renderMinIntervalNs = 1_000_000_000 `div` fromIntegral targetRenderFps

-- | Minimum milliseconds between live frame repaints at 'targetRenderFps'.
renderMinIntervalMs :: Double
renderMinIntervalMs = 1000.0 / fromIntegral targetRenderFps

-- | Derived single-core CPU percentage consumed at 'targetRenderFps' given frame duration in ms.
estimateCpuUsageAtTargetFps :: Double -> Double
estimateCpuUsageAtTargetFps frameMs =
  (fromIntegral targetRenderFps * frameMs / 1000.0) * 100.0

-- | Terminal emulator feature support matrix detected from environment and TERM capabilities.
data TerminalCaps = TerminalCaps
  { tcOsc8Hyperlinks :: !Bool        -- ^ OSC 8 clickable file:// and https:// links
  , tcUndercurl      :: !Bool        -- ^ SGR 4:3 wavy undercurl and SGR 58 color
  , tcOsc9Progress   :: !Bool        -- ^ OSC 9;4 taskbar/tab progress updates
  , tcTrueColor      :: !Bool        -- ^ 24-bit RGB truecolor support (legacy/backward-compatibility)
  , tcColorEnabled   :: !Bool        -- ^ General ANSI escape sequence enablement
  , tcColorDepth     :: !ColorDepth  -- ^ Exact supported color depth tier (§17)
  , tcGlyphSet       :: !GlyphSet    -- ^ Character and font rendering capability (§11)
  } deriving stock (Eq, Show)

-- | Minimalist baseline capabilities with no advanced sequences.
defaultCaps :: TerminalCaps
defaultCaps = TerminalCaps False False False True True DepthTrueColor24 GlyphRichUnicode

-- | Pure determination of color depth based on environment inspection.
pureDetectColorDepth :: [(String, String)] -> ColorDepth
pureDetectColorDepth env
  -- 1. NO_COLOR specification takes precedence over all other variables
  | hasEnv "NO_COLOR" = DepthMonochrome
  -- 2. Apple Terminal explicitly lacks 24-bit TrueColor support regardless of COLORTERM
  | getEnv "TERM_PROGRAM" == "Apple_Terminal" = DepthPalette256
  -- 3. Explicit FORCE_COLOR levels (0 disables forcing; 1=16, 2=256, 3=truecolor)
  | getEnv "FORCE_COLOR" == "3" = DepthTrueColor24
  | getEnv "FORCE_COLOR" == "2" = DepthPalette256
  -- 4. Confirmed 24-bit modern terminal emulators
  | isModernTrueColorTerminal = DepthTrueColor24
  -- 5. Explicit COLORTERM truecolor indication (non-Apple)
  | getEnv "COLORTERM" `elem` ["truecolor", "24bit"] = DepthTrueColor24
  -- 6. 256-color palette terminals
  | "256" `isInfixOf` getEnv "TERM" = DepthPalette256
  | getEnv "TERM" `elem` ["xterm-color", "screen", "tmux"] = DepthPalette256
  -- 7. Baseline ANSI 16 color (including FORCE_COLOR / CLICOLOR_FORCE non-empty & non-"0")
  | not (null (getEnv "TERM")) && getEnv "TERM" /= "dumb" = DepthAnsi16
  | isForceOn "FORCE_COLOR" || isForceOn "CLICOLOR_FORCE" = DepthAnsi16
  -- 8. Dumb terminal
  | otherwise = DepthMonochrome
  where
    getEnv k = fromMaybe "" (lookup k env)
    hasEnv k = case lookup k env of
      Just v  -> not (null v)
      Nothing -> False
    isForceOn k = case lookup k env of
      Just v  -> not (null v) && v /= "0"
      Nothing -> False
    termProg = getEnv "TERM_PROGRAM"
    term = getEnv "TERM"
    isModernTrueColorTerminal =
      termProg `elem` ["ghostty", "Ghostty", "iTerm.app", "WezTerm", "vscode", "alacritty"]
      || term `elem` ["xterm-ghostty", "xterm-kitty"]
      || hasEnv "WT_SESSION"

-- | Pure capability evaluation from an environment association list.
pureDetectCaps :: [(String, String)] -> TerminalCaps
pureDetectCaps env
  | hasEnv "NO_COLOR" = TerminalCaps False False False False False DepthMonochrome (pureDetectGlyphSet env)
  | otherwise =
      let termProg = getEnv "TERM_PROGRAM"
          term = getEnv "TERM"
          hasWt = hasEnv "WT_SESSION"
          vteVer = parseVte (getEnv "VTE_VERSION")
          isGhostty = termProg `elem` ["ghostty", "Ghostty"] || term == "xterm-ghostty"
          isIterm = termProg `elem` ["iTerm.app", "WezTerm"]
          isVscode = termProg == "vscode"
          isKitty = term == "xterm-kitty"
          isModernVte = vteVer >= 5000
          depth = pureDetectColorDepth env
          hasTrueColor = depth == DepthTrueColor24
          colorEnabled = depth /= DepthMonochrome
          glyphSet = pureDetectGlyphSet env

          supportsOsc8 = isGhostty || isIterm || isVscode || isKitty || hasWt || isModernVte || termProg == "alacritty"
          supportsUndercurl = isGhostty || isIterm || isKitty || isVscode || hasWt || isModernVte
          supportsOsc9 = isGhostty || isIterm || hasWt || isVscode
      in TerminalCaps
           { tcOsc8Hyperlinks = supportsOsc8
           , tcUndercurl      = supportsUndercurl
           , tcOsc9Progress   = supportsOsc9
           , tcTrueColor      = hasTrueColor
           , tcColorEnabled   = colorEnabled
           , tcColorDepth     = depth
           , tcGlyphSet       = glyphSet
           }
  where
    getEnv k = case lookup k env of
      Just v  -> v
      Nothing -> ""
    hasEnv k = case lookup k env of
      Just v  -> not (null v)
      Nothing -> False
    parseVte str =
      let digits = takeWhile isDigit str
      in if null digits then 0 else fromMaybe 0 (readMaybe digits :: Maybe Int)

-- | Generates an OSC 8 clickable hyperlink sequence, stripping ESC/BEL/control
-- characters from both URL and label to prevent escape injection (audit F-14).
formatOsc8Link :: Text -> Text -> Text
formatOsc8Link url text =
  let safeUrl = T.filter (\c -> ord c >= 0x20 && ord c /= 0x7F) url
      safeLbl = T.filter (\c -> ord c >= 0x20 && ord c /= 0x7F) text
  in "\ESC]8;;" <> safeUrl <> "\ESC\\" <> safeLbl <> "\ESC]8;;\ESC\\"

-- | Formats a clickable percent-encoded file:// URL hyperlink if supported (audit F-14).
formatFileHyperlink :: TerminalCaps -> FilePath -> Text -> Text
formatFileHyperlink caps path label
  | tcOsc8Hyperlinks caps = formatOsc8Link (pathToFileUri path) label
  | otherwise             = label

-- | Formats a clickable documentation URL hyperlink if supported.
formatDocHyperlink :: TerminalCaps -> Text -> Text
formatDocHyperlink caps url
  | tcOsc8Hyperlinks caps = formatOsc8Link url url
  | otherwise             = url

-- | Emits SGR 4:3 undercurl with SGR 58 underline RGB colour and standard
-- SGR 59 underline-colour reset (audit F-14).
formatUndercurl :: TerminalCaps -> (Int, Int, Int) -> Text -> Text
formatUndercurl caps (r, g, b) text
  | not (tcColorEnabled caps) = text
  | tcUndercurl caps =
      let rS = T.pack (show r)
          gS = T.pack (show g)
          bS = T.pack (show b)
      in "\ESC[4:3m\ESC[58;2;" <> rS <> ";" <> gS <> ";" <> bS <> "m" <> text <> "\ESC[59m\ESC[4:0m"
  | otherwise = "\ESC[4m" <> text <> "\ESC[24m"

-- | Taskbar/tab progress states for modern terminal emulators (OSC 9;4).
data TaskbarState
  = TaskbarClear
  | TaskbarNormal
  | TaskbarError
  | TaskbarIndeterminate
  | TaskbarPaused
  deriving stock (Eq, Show)

-- | Generates an OSC 9;4 progress sequence to stream taskbar/window tab progress state.
formatOsc9Progress :: TerminalCaps -> TaskbarState -> Int -> Text
formatOsc9Progress caps st pct
  | not (tcOsc9Progress caps) = ""
  | otherwise =
      let clamped = max 0 (min 100 pct)
          cmdCode = case st of
            TaskbarClear         -> "0;0"
            TaskbarNormal        -> "1;" <> T.pack (show clamped)
            TaskbarError         -> "2;" <> T.pack (show clamped)
            TaskbarIndeterminate -> "3;0"
            TaskbarPaused        -> "4;" <> T.pack (show clamped)
      in "\ESC]9;4;" <> cmdCode <> "\ESC\\"

-- | Formats a diagnostic using detected terminal capabilities for hyperlinks and undercurls.
formatDiagnosticWithCaps :: TerminalCaps -> ErrorStyle -> DiagnosticPayload -> Text
formatDiagnosticWithCaps caps style diag = asciiFor (tcGlyphSet caps) $
  let sanPol = if tcColorDepth caps == DepthMonochrome then StripAll else SgrOnly
      san = unSafeText . sanitize sanPol
      span' = diagSpan diag
      rawLoc = san (spanLocation span')
      loc = if spanKnown span' then formatFileHyperlink caps (spanFile span') rawLoc else rawLoc

      sevStr = case diagSeverity diag of
        SeverityError   -> formatUndercurl caps (255, 95, 95) (if style == ErrorFriendly then "ERROR" else "error")
        SeverityWarning -> formatUndercurl caps (255, 175, 0) (if style == ErrorFriendly then "WARNING" else "warning")
        SeverityInfo    -> if style == ErrorFriendly then "INFO" else "info"

      codeStr = case diagCode diag of
        Just c  -> " [GHC-" <> T.pack (show c) <> "]"
        Nothing -> ""
      flagStr = case diagFlag diag of
        Just f  -> " [" <> san f <> "]"
        Nothing -> ""

      docUrl c = "https://errors.haskell.org/messages/GHC-" <> T.pack (show c)
      docLink c = formatDocHyperlink caps (docUrl c)
  in case style of
       ErrorClassic ->
         let header = loc <> ": " <> sevStr <> ":" <> codeStr <> flagStr
             msgLines = map (("    " <>) . san) (diagMessage diag)
             hintLines = map (\h -> "    • Help: " <> san h) (diagHints diag)
             docLine = case diagCode diag of
               Just c  -> ["    • Documentation: " <> docLink c <> " (derived)"]
               Nothing -> []
         in T.unlines ([header] <> msgLines <> hintLines <> docLine)
       ErrorFriendly ->
         let header = "┌─ " <> sevStr <> codeStr <> flagStr <> "\n"
                   <> "│  Location: " <> loc <> "\n"
                   <> "│"
             msgLines = map (("│  " <>) . san) (diagMessage diag)
             hintLines = if null (diagHints diag)
                           then []
                           else "│" : map (\h -> "│  • Suggestion: " <> san h) (diagHints diag)
             docLine = case diagCode diag of
               Just c  -> ["│  • Error docs: " <> docLink c <> " (derived)"]
               Nothing -> []
             footer = "└─────────────────────────────────────────────────────────────"
         in T.unlines ([header] <> msgLines <> hintLines <> docLine <> [footer])
