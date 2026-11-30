{-# LANGUAGE CPP #-}
-- |
-- Module      : Buildr.Width
-- Description : Terminal cell width, truncation and in-place frame painting (pure).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure functions about how text occupies a terminal: cell width of a code point,
-- visible width and cell-accurate truncation of text containing ANSI/OSC
-- sequences, and the byte stream that repaints a live frame in place. Split
-- out of "Buildr.Terminal" so pure renderers do not depend on an IO adapter.
module Buildr.Width
  ( charCellWidth
  , visibleWidth
  , truncateToCols
  , paintFrame
  ) where

import Data.Char
    ( ord,
      GeneralCategory(Format, NonSpacingMark, EnclosingMark),
      generalCategory )
import Data.Text ( Text )
import qualified Data.Text as T
    ( pack, intercalate, lines, unpack )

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
