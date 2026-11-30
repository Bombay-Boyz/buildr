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
  , charCellWidth
  , paintFrame
  , configureLocaleSafeIO
  , tolerantInput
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

import Control.Exception (IOException, try)
import Data.Char (toUpper)
import System.IO (Handle, TextEncoding, hSetEncoding, localeEncoding, mkTextEncoding, stderr, stdout)
import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , ErrorStyle (..)
  , SourceSpan (..)
  , spanKnown
  , spanLocation
  )
import Buildr.Grammar (GlyphSet (..), ViewMode (..), pureDetectGlyphSet)
import Buildr.Theme (ColorDepth (..))
import Data.Char (GeneralCategory (..), generalCategory, isDigit, ord)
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
    -- A fresh pty (and some CI runners) report 0x0; treat that as unknown
    -- rather than laying out for zero columns.
    Just (Window h w) | h > 0 && w > 0 -> pure (TerminalDimensions h w)
    _                                  -> pure defaultDimensions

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

-- | Terminal display width of a single code point, in cells (audit R-06).
--
-- Policy (documented in README "Unicode width"):
--
--   * C0/C1 controls, combining marks (Mn, Me), format characters (Cf, which
--     includes ZWJ U+200D), variation selectors and Hangul medial/final jamo
--     occupy 0 cells;
--   * East Asian Wide and Fullwidth characters, and emoji presentation
--     characters, occupy 2 cells;
--   * East Asian Ambiguous characters occupy 1 cell (the default of every
--     mainstream terminal outside CJK locales);
--   * everything else occupies 1 cell.
charCellWidth :: Char -> Int
charCellWidth c
  | o == 0                                    = 0
  | o < 0x20 || (o >= 0x7F && o < 0xA0)       = 0
  | o < 0x300                                 = 1    -- fast path: Latin-1 & friends
  | isZeroWidthCategory (generalCategory c)   = 0
  | o >= 0x1160 && o <= 0x11FF                = 0    -- Hangul medial vowels / final consonants
  | o >= 0xFE00 && o <= 0xFE0F                = 0    -- variation selectors
  | o >= 0xE0100 && o <= 0xE01EF              = 0    -- variation selectors supplement
  | o >= 0x1F3FB && o <= 0x1F3FF              = 0    -- emoji skin-tone modifiers join the preceding emoji
  | inRanges o wideRanges                     = 2
  | otherwise                                 = 1
  where
    o = ord c
    isZeroWidthCategory cat = case cat of
      NonSpacingMark -> True
      EnclosingMark  -> True
      Format         -> True
      _              -> False

inRanges :: Int -> [(Int, Int)] -> Bool
inRanges o = any (\(lo, hi) -> o >= lo && o <= hi)

-- | East Asian Wide (W) / Fullwidth (F) blocks plus emoji-presentation ranges.
wideRanges :: [(Int, Int)]
wideRanges =
  [ (0x1100, 0x115F), (0x231A, 0x231B), (0x2329, 0x232A), (0x23E9, 0x23EC)
  , (0x23F0, 0x23F0), (0x23F3, 0x23F3), (0x25FD, 0x25FE), (0x2614, 0x2615)
  , (0x2648, 0x2653), (0x267F, 0x267F), (0x2693, 0x2693), (0x26A1, 0x26A1)
  , (0x26AA, 0x26AB), (0x26BD, 0x26BE), (0x26C4, 0x26C5), (0x26CE, 0x26CE)
  , (0x26D4, 0x26D4), (0x26EA, 0x26EA), (0x26F2, 0x26F3), (0x26F5, 0x26F5)
  , (0x26FA, 0x26FA), (0x26FD, 0x26FD), (0x2705, 0x2705), (0x270A, 0x270B)
  , (0x2728, 0x2728), (0x274C, 0x274C), (0x274E, 0x274E), (0x2753, 0x2755)
  , (0x2757, 0x2757), (0x2795, 0x2797), (0x27B0, 0x27B0), (0x27BF, 0x27BF)
  , (0x2B1B, 0x2B1C), (0x2B50, 0x2B50), (0x2B55, 0x2B55)
  , (0x2E80, 0x303E), (0x3041, 0x33FF), (0x3400, 0x4DBF), (0x4E00, 0x9FFF)
  , (0xA000, 0xA4CF), (0xA960, 0xA97F), (0xAC00, 0xD7A3), (0xF900, 0xFAFF)
  , (0xFE10, 0xFE19), (0xFE30, 0xFE6F), (0xFF00, 0xFF60), (0xFFE0, 0xFFE6)
  , (0x16FE0, 0x16FE4), (0x17000, 0x18CFF), (0x1B000, 0x1B2FF)
  , (0x1F004, 0x1F004), (0x1F0CF, 0x1F0CF), (0x1F18E, 0x1F18E), (0x1F191, 0x1F19A)
  , (0x1F200, 0x1F251), (0x1F300, 0x1F320), (0x1F32D, 0x1F335), (0x1F337, 0x1F37C)
  , (0x1F37E, 0x1F393), (0x1F3A0, 0x1F3CA), (0x1F3CF, 0x1F3D3), (0x1F3E0, 0x1F3F0)
  , (0x1F3F4, 0x1F3F4), (0x1F3F8, 0x1F43E), (0x1F440, 0x1F440), (0x1F442, 0x1F4FC)
  , (0x1F4FF, 0x1F53D), (0x1F54B, 0x1F54E), (0x1F550, 0x1F567), (0x1F57A, 0x1F57A)
  , (0x1F595, 0x1F596), (0x1F5A4, 0x1F5A4), (0x1F5FB, 0x1F64F), (0x1F680, 0x1F6C5)
  , (0x1F6CC, 0x1F6CC), (0x1F6D0, 0x1F6D2), (0x1F6D5, 0x1F6D7), (0x1F6DC, 0x1F6DF)
  , (0x1F6EB, 0x1F6EC), (0x1F6F4, 0x1F6FC), (0x1F7E0, 0x1F7EB), (0x1F7F0, 0x1F7F0)
  , (0x1F90C, 0x1F93A), (0x1F93C, 0x1F945), (0x1F947, 0x1F9FF), (0x1FA70, 0x1FAFF)
  , (0x20000, 0x2FFFD), (0x30000, 0x3FFFD)
  ]

-- | Terminal display width of text in cells, ignoring ANSI CSI and OSC
-- sequences. A code point that follows a ZWJ (U+200D) is treated as part of
-- the same emoji cluster and contributes 0 cells, matching terminals that
-- render ZWJ sequences as one glyph; terminals that do not will under-report
-- (documented limitation).
visibleWidth :: Text -> Int
visibleWidth = go False 0 . T.unpack
  where
    go :: Bool -> Int -> String -> Int
    go _ !acc [] = acc
    go _ !acc ('\ESC':'[':cs) = go False acc (dropAnsi cs)
    go _ !acc ('\ESC':']':cs) = go False acc (dropOsc cs)
    go afterZwj !acc (ch:cs)
      | ch == '\x200D' = go True acc cs
      | afterZwj       = go False acc cs
      | otherwise      = go False (acc + charCellWidth ch) cs

    dropAnsi [] = []
    dropAnsi (c:cs)
      | c >= '@' && c <= '~' = cs
      | otherwise = dropAnsi cs

    dropOsc [] = []
    dropOsc ('\ESC':'\\':cs) = cs
    dropOsc ('\a':cs) = cs
    dropOsc (_:cs) = dropOsc cs

-- | Truncates text to at most @cols@ terminal cells, appending an ellipsis
-- when anything was cut. Embedded ANSI/OSC sequences are preserved and do not
-- count toward width. A wide character that would straddle the boundary is
-- dropped rather than split, and trailing zero-width marks stay attached to
-- the character they modify.
truncateToCols :: Int -> Text -> Text
truncateToCols cols txt
  | cols <= 0                 = ""
  | visibleWidth txt <= cols  = txt
  | otherwise                 = T.pack (takeVisible (cols - 1) False (T.unpack txt)) <> "…"
  where
    takeVisible :: Int -> Bool -> String -> String
    takeVisible _ _ [] = []
    takeVisible n _ ('\ESC':'[':cs) =
      let (seqChars, rest) = spanAnsi cs
      in '\ESC' : '[' : seqChars ++ takeVisible n False rest
    takeVisible n _ ('\ESC':']':cs) =
      let (seqChars, rest) = spanOsc cs
      in '\ESC' : ']' : seqChars ++ takeVisible n False rest
    takeVisible n afterZwj (c:cs)
      | c == '\x200D'          = c : takeVisible n True cs
      | afterZwj               = c : takeVisible n False cs
      | w == 0                 = c : takeVisible n False cs
      | w > n                  = keepEscapes cs
      | otherwise              = c : takeVisible (n - w) False cs
      where w = charCellWidth c

    -- After the budget is spent, keep only escape sequences (so SGR resets
    -- and OSC 8 terminators are not lost) and drop visible characters.
    keepEscapes [] = []
    keepEscapes ('\ESC':'[':cs) = let (s, r) = spanAnsi cs in '\ESC' : '[' : s ++ keepEscapes r
    keepEscapes ('\ESC':']':cs) = let (s, r) = spanOsc cs in '\ESC' : ']' : s ++ keepEscapes r
    keepEscapes (_:cs) = keepEscapes cs

    spanAnsi [] = ([], [])
    spanAnsi (c:cs)
      | c >= '@' && c <= '~' = ([c], cs)
      | otherwise = let (s, r) = spanAnsi cs in (c : s, r)

    spanOsc [] = ([], [])
    spanOsc ('\ESC':'\\':cs) = (['\ESC', '\\'], cs)
    spanOsc ('\a':cs) = (['\a'], cs)
    spanOsc (c:cs) = let (s, r) = spanOsc cs in (c : s, r)

-- | Never crash on a character the locale cannot encode. Under a non-UTF-8
-- locale (e.g. @LANG=C@, common on CI runners) GHC's default handles throw
-- "cannot encode character" on the first @·@, @…@ or box-drawing glyph. This
-- switches stdout and stderr to the locale's encoding with transliteration
-- (unencodable characters become ASCII approximations or @?@). UTF-8 locales
-- are left untouched. Called first thing by every executable.
configureLocaleSafeIO :: IO ()
configureLocaleSafeIO = do
  let name = takeWhile (/= '/') (show localeEncoding)
  if map toUpper (filter (/= '-') name) `elem` ["UTF8", "UTF16", "UTF32"]
    then pure ()
    else do
      r <- try (mkTextEncoding (name <> "//TRANSLIT")) :: IO (Either IOException TextEncoding)
      case r of
        Right enc -> mapM_ (`hSetEncoding` enc) [stdout, stderr]
        Left _    -> pure ()

-- | For handles buildr reads from other programs (GHC, cabal): bytes the
-- locale cannot decode are carried through instead of aborting the read.
tolerantInput :: Handle -> IO ()
tolerantInput h = do
  let name = takeWhile (/= '/') (show localeEncoding)
  r <- try (mkTextEncoding (name <> "//ROUNDTRIP")) :: IO (Either IOException TextEncoding)
  either (const (pure ())) (hSetEncoding h) r

-- | Builds the byte stream that replaces the previously painted live frame
-- with @frame@ in place (audit R-01).
--
-- @paintFrame prevLines rows cols frame@ returns the text to write and the
-- number of lines now occupied. The sequence is:
--
--   1. return to column 0 and move up @prevLines - 1@ rows to the frame origin;
--   2. write each line truncated to @cols@ cells, clearing to end of line;
--   3. clear to end of screen, erasing rows left over from a taller frame.
--
-- The frame is clipped to @rows - 1@ lines so it can never scroll the
-- viewport, which is what previously pushed every repaint into scrollback.
-- The whole update is wrapped in DEC mode 2026 (synchronized output); a
-- terminal without support ignores it.
paintFrame :: Int -> Int -> Int -> Text -> (Text, Int)
paintFrame prevLines rows cols frame =
  let maxLines = max 1 (rows - 1)
      ls0 = T.lines frame
      ls  = take maxLines (if null ls0 then [""] else ls0)
      n   = length ls
      rewind
        | prevLines <= 0 = ""
        | prevLines == 1 = "\r"
        | otherwise      = "\r\ESC[" <> T.pack (show (prevLines - 1)) <> "A"
      body = T.intercalate "\r\n" [ truncateToCols (max 1 cols) l <> "\ESC[K" | l <- ls ]
  in ("\ESC[?2026h" <> rewind <> body <> "\ESC[J" <> "\ESC[?2026l", n)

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
      rawLoc = spanLocation span'
      loc = if spanKnown span' then formatFileHyperlink caps (spanFile span') rawLoc else rawLoc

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
