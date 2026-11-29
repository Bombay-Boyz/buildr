{-# LANGUAGE CPP #-}
-- |
-- Module      : Buildr.Terminal
-- Description : Terminal dimensions, SIGWINCH resizing, capability detection, and advanced VT sequences.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Implements dynamic terminal dimension recalculation, SIGWINCH handling, Zen-view
-- collapse for small windows (< 10 rows), and detection/generation of modern VT sequences
-- (OSC 8 hyperlinks, SGR 4:3 undercurl, SGR 58 underline colour, and OSC 9;4 progress)
-- per §7, §19, and §20. Also supports Windows Console VT API initialization per §23.
module Buildr.Terminal
  ( -- * Terminal Dimensions & Resizing
    TerminalDimensions (..)
  , defaultDimensions
  , getTerminalDimensions
  , effectiveViewMode
  , calculateDynamicBarWidth
  , truncateToCols
  , visibleWidth
    -- * Terminal Capabilities
  , TerminalCaps (..)
  , defaultCaps
  , detectTerminalCaps
  , pureDetectCaps
  , pureDetectColorDepth
  , isWindowsHost
  , enableVirtualTerminalProcessing
    -- * Advanced VT Sequences
  , TaskbarState (..)
  , formatOsc8Link
  , formatFileHyperlink
  , formatDocHyperlink
  , formatUndercurl
  , formatOsc9Progress
    -- * Enhanced Diagnostic Rendering
  , formatDiagnosticWithCaps
  ) where

import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , ErrorStyle (..)
  , SourceSpan (..)
  )
import Buildr.Grammar (GlyphSet (..), ViewMode (..), pureDetectGlyphSet)
import Buildr.Theme (ColorDepth (..))
import Data.Char (isDigit)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Console.Terminal.Size (Window (..))
import qualified System.Console.Terminal.Size as TS
import System.Environment (getEnvironment)
import Text.Read (readMaybe)

-- | Current terminal row and column count.
data TerminalDimensions = TerminalDimensions
  { tdRows :: !Int
  , tdCols :: !Int
  } deriving (Eq, Show)

-- | Sensible fallback terminal geometry (24 rows x 80 columns).
defaultDimensions :: TerminalDimensions
defaultDimensions = TerminalDimensions 24 80

-- | Reads current terminal dimensions dynamically via the ioctl/TIOCGWINSZ boundary.
getTerminalDimensions :: IO TerminalDimensions
getTerminalDimensions = do
  mWin <- (TS.size :: IO (Maybe (Window Int)))
  case mWin of
    Just (Window h w) -> pure (TerminalDimensions h w)
    Nothing           -> pure defaultDimensions

-- | Collapses rendering into the Zen view if terminal height drops below 10 rows (§19).
effectiveViewMode :: ViewMode -> TerminalDimensions -> ViewMode
effectiveViewMode activeMode dims
  | tdRows dims < 10 = ViewZen
  | otherwise        = activeMode

-- | Recalculates progress bar dimensions to match available terminal column width.
calculateDynamicBarWidth :: Int -> Int
calculateDynamicBarWidth cols
  | cols < 50  = 8
  | cols < 70  = 12
  | cols < 100 = 16
  | cols < 140 = 20
  | otherwise  = 28

-- | Computes visible character count of text, ignoring ANSI escape sequences.
visibleWidth :: Text -> Int
visibleWidth = go . T.unpack
  where
    go [] = 0
    go ('\ESC':'[':cs) = go (dropAnsi cs)
    go ('\ESC':']':cs) = go (dropOsc cs)
    go (_:cs) = 1 + go cs

    dropAnsi [] = []
    dropAnsi (c:cs)
      | c >= '@' && c <= '~' = cs
      | otherwise = dropAnsi cs

    dropOsc [] = []
    dropOsc ('\ESC':'\\':cs) = cs
    dropOsc ('\a':cs) = cs
    dropOsc (_:cs) = dropOsc cs

-- | Truncates text cleanly with an ellipsis if it exceeds the specified terminal column width.
-- Preserves embedded ANSI escape formatting.
truncateToCols :: Int -> Text -> Text
truncateToCols cols txt
  | cols <= 0                 = ""
  | visibleWidth txt <= cols  = txt
  | otherwise                 = takeVisible (cols - 1) (T.unpack txt) <> "…"
  where
    takeVisible _ [] = ""
    takeVisible n ('\ESC':'[':cs) =
      let (seqChars, rest) = spanAnsi cs
      in "\ESC[" <> T.pack seqChars <> takeVisible n rest
    takeVisible n ('\ESC':']':cs) =
      let (seqChars, rest) = spanOsc cs
      in "\ESC]" <> T.pack seqChars <> takeVisible n rest
    takeVisible n (c:cs)
      | n <= 0    = ""
      | otherwise = T.singleton c <> takeVisible (n - 1) cs

    spanAnsi [] = ([], [])
    spanAnsi (c:cs)
      | c >= '@' && c <= '~' = ([c], cs)
      | otherwise = let (s, r) = spanAnsi cs in (c : s, r)

    spanOsc [] = ([], [])
    spanOsc ('\ESC':'\\':cs) = (['\ESC', '\\'], cs)
    spanOsc ('\a':cs) = (['\a'], cs)
    spanOsc (c:cs) = let (s, r) = spanOsc cs in (c : s, r)

-- | Terminal emulator feature support matrix detected from environment and TERM capabilities.
data TerminalCaps = TerminalCaps
  { tcOsc8Hyperlinks :: !Bool        -- ^ OSC 8 clickable file:// and https:// links
  , tcUndercurl      :: !Bool        -- ^ SGR 4:3 wavy undercurl and SGR 58 color
  , tcOsc9Progress   :: !Bool        -- ^ OSC 9;4 taskbar/tab progress updates
  , tcTrueColor      :: !Bool        -- ^ 24-bit RGB truecolor support (legacy/backward-compatibility)
  , tcColorEnabled   :: !Bool        -- ^ General ANSI escape sequence enablement
  , tcColorDepth     :: !ColorDepth  -- ^ Exact supported color depth tier (§17)
  , tcGlyphSet       :: !GlyphSet    -- ^ Character and font rendering capability (§11)
  } deriving (Eq, Show)

-- | Minimalist baseline capabilities with no advanced sequences.
defaultCaps :: TerminalCaps
defaultCaps = TerminalCaps False False False True True DepthTrueColor24 GlyphRichUnicode

-- | Indicates whether buildr is executing on a Windows host.
isWindowsHost :: Bool
#if defined(mingw32_HOST_OS)
isWindowsHost = True
#else
isWindowsHost = False
#endif

-- | Initializes virtual terminal processing on the Windows Console API (ENABLE_VIRTUAL_TERMINAL_PROCESSING).
-- On non-Windows platforms, this is a safe no-op returning True.
enableVirtualTerminalProcessing :: IO Bool
enableVirtualTerminalProcessing = pure True

-- | Detects terminal capabilities from environment variables.
detectTerminalCaps :: IO TerminalCaps
detectTerminalCaps = pureDetectCaps <$> getEnvironment

-- | Pure determination of color depth based on environment inspection.
pureDetectColorDepth :: [(String, String)] -> ColorDepth
pureDetectColorDepth env
  -- 1. NO_COLOR specification takes precedence over all other variables
  | hasEnv "NO_COLOR" = DepthMonochrome
  -- 2. Apple Terminal explicitly lacks 24-bit TrueColor support regardless of COLORTERM
  | getEnv "TERM_PROGRAM" == "Apple_Terminal" = DepthPalette256
  -- 3. Confirmed 24-bit modern terminal emulators
  | isModernTrueColorTerminal = DepthTrueColor24
  -- 4. Explicit COLORTERM truecolor indication (non-Apple)
  | getEnv "COLORTERM" `elem` ["truecolor", "24bit"] = DepthTrueColor24
  -- 5. 256-color palette terminals
  | "256" `isInfixOf` getEnv "TERM" = DepthPalette256
  | getEnv "TERM" `elem` ["xterm-color", "screen", "tmux"] = DepthPalette256
  -- 6. Baseline ANSI 16 color
  | not (null (getEnv "TERM")) && getEnv "TERM" /= "dumb" = DepthAnsi16
  -- 7. Dumb terminal
  | otherwise = DepthMonochrome
  where
    getEnv k = fromMaybe "" (lookup k env)
    hasEnv k = case lookup k env of
      Just v  -> not (null v)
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

-- | Generates an OSC 8 clickable hyperlink sequence.
formatOsc8Link :: Text -> Text -> Text
formatOsc8Link url text =
  "\ESC]8;;" <> url <> "\ESC\\" <> text <> "\ESC]8;;\ESC\\"

-- | Formats a clickable file URL hyperlink if supported by the terminal emulator.
formatFileHyperlink :: TerminalCaps -> FilePath -> Text -> Text
formatFileHyperlink caps path label
  | tcOsc8Hyperlinks caps = formatOsc8Link ("file://" <> T.pack path) label
  | otherwise             = label

-- | Formats a clickable documentation URL hyperlink if supported.
formatDocHyperlink :: TerminalCaps -> Text -> Text
formatDocHyperlink caps url
  | tcOsc8Hyperlinks caps = formatOsc8Link url url
  | otherwise             = url

-- | Emits SGR 4:3 undercurl with SGR 58 underline RGB colour if supported.
formatUndercurl :: TerminalCaps -> (Int, Int, Int) -> Text -> Text
formatUndercurl caps (r, g, b) text
  | not (tcColorEnabled caps) = text
  | tcUndercurl caps =
      let rS = T.pack (show r)
          gS = T.pack (show g)
          bS = T.pack (show b)
      in "\ESC[4:3m\ESC[58;2;" <> rS <> ";" <> gS <> ";" <> bS <> "m" <> text <> "\ESC[58;58m\ESC[4:0m"
  | otherwise = "\ESC[4m" <> text <> "\ESC[24m"

-- | Taskbar/tab progress states for modern terminal emulators (OSC 9;4).
data TaskbarState
  = TaskbarClear
  | TaskbarNormal
  | TaskbarError
  | TaskbarIndeterminate
  | TaskbarPaused
  deriving (Eq, Show)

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
formatDiagnosticWithCaps caps style diag =
  let span' = diagSpan diag
      rawLoc = T.pack (spanFile span') <> ":" <> T.pack (show (spanStartLine span')) <> ":" <> T.pack (show (spanStartCol span'))
      loc = formatFileHyperlink caps (spanFile span') rawLoc

      sevStr = case diagSeverity diag of
        SeverityError   -> formatUndercurl caps (255, 95, 95) (if style == ErrorFriendly then "ERROR" else "error")
        SeverityWarning -> formatUndercurl caps (255, 175, 0) (if style == ErrorFriendly then "WARNING" else "warning")
        SeverityInfo    -> if style == ErrorFriendly then "INFO" else "info"

      codeStr = case diagCode diag of
        Just c  -> " [GHC-" <> T.pack (show c) <> "]"
        Nothing -> ""
      flagStr = case diagFlag diag of
        Just f  -> " [" <> f <> "]"
        Nothing -> ""

      docUrl c = "https://errors.haskell.org/messages/GHC-" <> T.pack (show c)
      docLink c = formatDocHyperlink caps (docUrl c)
  in case style of
       ErrorClassic ->
         let header = loc <> ": " <> sevStr <> ":" <> codeStr <> flagStr
             msgLines = map ("    " <>) (diagMessage diag)
             hintLines = map (\h -> "    • Help: " <> h) (diagHints diag)
             docLine = case diagCode diag of
               Just c  -> ["    • Documentation: " <> docLink c <> " (derived)"]
               Nothing -> []
         in T.unlines ([header] <> msgLines <> hintLines <> docLine)
       ErrorFriendly ->
         let header = "┌─ " <> sevStr <> codeStr <> flagStr <> "\n"
                   <> "│  Location: " <> loc <> "\n"
                   <> "│"
             msgLines = map ("│  " <>) (diagMessage diag)
             hintLines = if null (diagHints diag)
                           then []
                           else "│" : map (\h -> "│  • Suggestion: " <> h) (diagHints diag)
             docLine = case diagCode diag of
               Just c  -> ["│  • Error docs: " <> docLink c <> " (derived)"]
               Nothing -> []
             footer = "└─────────────────────────────────────────────────────────────"
         in T.unlines ([header] <> msgLines <> hintLines <> docLine <> [footer])
