{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}

-- |
-- Module      : Buildr.Grammar
-- Description : Visual Grammar v1 specification for states, glyphs, and 20-cell progress bars.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Published Visual Grammar v1 implementation. Guarantees:
--   * Distinction without colour: every state is unique by glyph and position.
--   * Exact 20-cell progress bars with unicode eighth-block fractional resolution.
--   * Strict totality without partial indexing or runtime exceptions (Standard 1.1, 5.2).
--   * Automatic glyph tiering and fallbacks (Unicode 15, Basic UTF-8, 7-bit ASCII).
module Buildr.Grammar
  ( -- * View Modes
    ViewMode (..)
  , allViewModes
  , viewModeName
  , parseViewModeText

    -- * Glyph Sets & Fallbacks
  , GlyphSet (..)
  , pureDetectGlyphSet
  , asciiOnly
  , asciiFor
  , asciiChromeOnly
  , asciiChromeFor

    -- * Visual States & Glyphs
  , VisualState (..)
  , stateGlyph
  , stateGlyphForSet
  , stateName

    -- * Progress Bar Specification
  , defaultBarWidth
  , renderBar
  , renderBarWithSet
  , renderSegmentedBar
  , renderSegmentedBarWithSet
  , lookupEighth
  ) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Char (toLower)
import Data.List (isInfixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

-- | Font and character rendering tier for terminal output.
data GlyphSet
  = -- | Full Unicode 15 with fractional 8th blocks and geometric markers
    GlyphRichUnicode
  | -- | Standard UTF-8 single-width blocks and common symbols
    GlyphBasicUtf8
  | -- | Strict 7-bit ASCII fallback for non-UTF8/legacy terminals
    GlyphAscii7
  deriving stock (Eq, Show, Generic)

instance ToJSON GlyphSet
instance FromJSON GlyphSet

-- | Pure detection of glyph capability from locale and environment.
-- Respects POSIX precedence: @LC_ALL@ (if non-empty) > @LC_CTYPE@ > @LANG@.
pureDetectGlyphSet :: [(String, String)] -> GlyphSet
pureDetectGlyphSet env
  | not isUtf8Locale = GlyphAscii7
  | getEnv "TERM" `elem` ["linux", "dumb"] = GlyphAscii7
  | otherwise = GlyphRichUnicode
 where
  getEnv k = fromMaybe "" (lookup k env)
  firstNonEmpty [] = ""
  firstNonEmpty (x : xs) = if null x then firstNonEmpty xs else x
  localeStr = firstNonEmpty [getEnv "LC_ALL", getEnv "LC_CTYPE", getEnv "LANG"]
  localeLower = map toLower localeStr
  isUtf8Locale = "utf-8" `isInfixOf` localeLower || "utf8" `isInfixOf` localeLower

-- | Closed sum of user-selectable viewing modes.
data ViewMode
  = ViewGraph
  | ViewDashboard
  | ViewZen
  | ViewMosaic
  | ViewPlain
  | ViewLinear
  deriving stock (Eq, Show, Generic)

instance ToJSON ViewMode
instance FromJSON ViewMode

-- | Exhaustive list of user-selectable view modes (single source of truth).
allViewModes :: [ViewMode]
allViewModes = [ViewGraph, ViewDashboard, ViewZen, ViewMosaic, ViewPlain, ViewLinear]

-- | Canonical CLI/config name for a 'ViewMode'.
viewModeName :: ViewMode -> Text
viewModeName = \case
  ViewGraph -> "graph"
  ViewDashboard -> "dashboard"
  ViewZen -> "zen"
  ViewMosaic -> "mosaic"
  ViewPlain -> "plain"
  ViewLinear -> "linear"

-- | Fail-closed parser for view mode names (accepts @compact@ as an alias for @zen@).
parseViewModeText :: Text -> Either Text ViewMode
parseViewModeText raw = case T.toLower (T.strip raw) of
  "graph" -> Right ViewGraph
  "dashboard" -> Right ViewDashboard
  "zen" -> Right ViewZen
  "compact" -> Right ViewZen
  "mosaic" -> Right ViewMosaic
  "plain" -> Right ViewPlain
  "linear" -> Right ViewLinear
  other ->
    let accepted = T.intercalate ", " (map viewModeName allViewModes)
     in Left ("Unknown view mode: '" <> other <> "'. Expected one of: " <> accepted <> " (alias: compact for zen).")

-- | Semantic visual states recognized in Visual Grammar v1.
data VisualState
  = VisDone
  | VisCompiling
  | VisOverrun
  | VisNoHistory
  | VisWaiting
  | VisSkipped
  | VisFolded
  | VisFailed
  | VisBlocked
  | VisNotReached
  deriving stock (Eq, Show, Generic)

instance ToJSON VisualState
instance FromJSON VisualState

-- | Fixed width of progress bars across all standard views.
defaultBarWidth :: Int
defaultBarWidth = 20

-- | Assigns a unique Unicode glyph to each visual state using default Rich Unicode.
-- Distinct glyphs ensure distinction without colour.
stateGlyph :: VisualState -> Char
stateGlyph = \case
  VisDone -> '●'
  VisCompiling -> '◐'
  VisOverrun -> '▲'
  VisNoHistory -> '◎'
  VisWaiting -> '○'
  VisSkipped -> '◇'
  VisFolded -> '▸'
  VisFailed -> '✖'
  VisBlocked -> '⊘'
  VisNotReached -> '◌'

-- | Returns the visual state glyph formatted as Text for a given glyph set.
stateGlyphForSet :: GlyphSet -> VisualState -> Text
stateGlyphForSet GlyphRichUnicode = \case
  VisDone -> "●"
  VisCompiling -> "◐"
  VisOverrun -> "▲"
  VisNoHistory -> "◎"
  VisWaiting -> "○"
  VisSkipped -> "◇"
  VisFolded -> "▸"
  VisFailed -> "✖"
  VisBlocked -> "⊘"
  VisNotReached -> "◌"
stateGlyphForSet GlyphBasicUtf8 = \case
  VisDone -> "✔"
  VisCompiling -> "o"
  VisOverrun -> "!"
  VisNoHistory -> "?"
  VisWaiting -> "·"
  VisSkipped -> "-"
  VisFolded -> ">"
  VisFailed -> "X"
  VisBlocked -> "#"
  VisNotReached -> "."
stateGlyphForSet GlyphAscii7 = \case
  VisDone -> "[O]"
  VisCompiling -> "[>]"
  VisOverrun -> "[!]"
  VisNoHistory -> "[?]"
  VisWaiting -> "[ ]"
  VisSkipped -> "[-]"
  VisFolded -> " > "
  VisFailed -> "[X]"
  VisBlocked -> "[#]"
  VisNotReached -> "[.]"

-- | Canonical human-readable label for a visual state.
stateName :: VisualState -> Text
stateName = \case
  VisDone -> "done"
  VisCompiling -> "compiling"
  VisOverrun -> "overrun"
  VisNoHistory -> "no history"
  VisWaiting -> "waiting"
  VisSkipped -> "skipped"
  VisFolded -> "folded"
  VisFailed -> "failed"
  VisBlocked -> "blocked"
  VisNotReached -> "not reached"

-- | Maps eighth-block remainder (1-7) to its unicode character totally.
lookupEighth :: Int -> Char
lookupEighth = \case
  1 -> '▏'
  2 -> '▎'
  3 -> '▍'
  4 -> '▌'
  5 -> '▋'
  6 -> '▊'
  7 -> '▉'
  _ -> ' '

-- | Formats a fractional progress bar of exact width with eighth-block precision using Rich Unicode.
renderBar :: Int -> Double -> Text
renderBar = renderBarWithSet GlyphRichUnicode

-- | Formats a progress bar adapted to the terminal's glyph set.
renderBarWithSet :: GlyphSet -> Int -> Double -> Text
renderBarWithSet GlyphRichUnicode width ratio
  | width <= 0 = ""
  | otherwise =
      let clamped = max 0.0 (min 1.0 ratio)
          totalEighths = round (clamped * fromIntegral (width * 8)) :: Int
          fullBlocks = min width (totalEighths `div` 8)
          remEighth = totalEighths `mod` 8
          emptyBlocks = max 0 (width - fullBlocks - if remEighth > 0 then 1 else 0)
          fractionChar =
            if remEighth > 0 && fullBlocks < width
              then [lookupEighth remEighth]
              else ""
          fullStr = replicate fullBlocks '█'
          emptyStr = replicate emptyBlocks ' '
       in "[" <> T.pack (fullStr <> fractionChar <> emptyStr) <> "]"
renderBarWithSet GlyphBasicUtf8 width ratio
  | width <= 0 = ""
  | otherwise =
      let clamped = max 0.0 (min 1.0 ratio)
          full = round (clamped * fromIntegral width) :: Int
          empty = max 0 (width - full)
       in "[" <> T.replicate full "█" <> T.replicate empty " " <> "]"
renderBarWithSet GlyphAscii7 width ratio
  | width <= 0 = ""
  | otherwise =
      let clamped = max 0.0 (min 1.0 ratio)
          full = round (clamped * fromIntegral width) :: Int
          empty = max 0 (width - full)
       in "[" <> T.replicate full "=" <> T.replicate empty " " <> "]"

-- | Renders a composite segmented bar showing completed, blocked, and remaining segments using Rich Unicode.
renderSegmentedBar :: Int -> Int -> Int -> Int -> Text
renderSegmentedBar = renderSegmentedBarWithSet GlyphRichUnicode

-- | Renders a composite segmented bar adapted to the terminal's glyph set.
renderSegmentedBarWithSet :: GlyphSet -> Int -> Int -> Int -> Int -> Text
renderSegmentedBarWithSet GlyphAscii7 width doneCount blockedCount totalCount
  | totalCount <= 0 || width <= 0 = "[" <> T.replicate width " " <> "]"
  | otherwise =
      let doneCells = (doneCount * width) `div` totalCount
          blockedCells = (blockedCount * width) `div` totalCount
          remCells = max 0 (width - doneCells - blockedCells)
       in "["
            <> T.replicate doneCells "="
            <> T.replicate blockedCells "."
            <> T.replicate remCells " "
            <> "]"
renderSegmentedBarWithSet _ width doneCount blockedCount totalCount
  | totalCount <= 0 || width <= 0 = "[" <> T.replicate width " " <> "]"
  | otherwise =
      let doneCells = (doneCount * width) `div` totalCount
          blockedCells = (blockedCount * width) `div` totalCount
          remCells = max 0 (width - doneCells - blockedCells)
       in "["
            <> T.replicate doneCells "█"
            <> T.replicate blockedCells "░"
            <> T.replicate remCells " "
            <> "]"

-- | Pure-ASCII rendering for terminals without UTF-8 (pending item 10).
-- Every character maps to exactly one ASCII character, so a line keeps its
-- width after truncation and a live frame cannot start wrapping. buildr's own
-- chrome gets readable equivalents; anything else non-ASCII (including text
-- that came from GHC) becomes @?@.
asciiOnly :: Text -> Text
asciiOnly = T.map toAscii
 where
  toAscii c
    | c < '\x80' = c
    | otherwise = case c of
        '·' -> '.'
        '…' -> '~'
        '→' -> '>'
        '▸' -> '>'
        '▶' -> '>'
        '×' -> 'x'
        '≈' -> '~'
        '↑' -> '^'
        '↓' -> 'v'
        '•' -> '*'
        '─' -> '-'
        '│' -> '|'
        '├' -> '|'
        '┌' -> '+'
        '└' -> '+'
        '╳' -> 'X'
        '░' -> '.'
        '█' -> '#'
        '§' -> 'S'
        '‘' -> '\''
        '’' -> '\''
        '“' -> '"'
        '”' -> '"'
        '–' -> '-'
        '—' -> '-'
        _ -> '?'

-- | Transliterates buildr's own UI chrome glyphs to ASCII while preserving
-- non-ASCII user identifiers and compiler messages verbatim (IMP-R03b).
asciiChromeOnly :: Text -> Text
asciiChromeOnly = T.map toChromeAscii
 where
  toChromeAscii c
    | c < '\x80' = c
    | otherwise = case c of
        '·' -> '.'
        '…' -> '~'
        '→' -> '>'
        '▸' -> '>'
        '▶' -> '>'
        '×' -> 'x'
        '≈' -> '~'
        '↑' -> '^'
        '↓' -> 'v'
        '•' -> '*'
        '─' -> '-'
        '│' -> '|'
        '├' -> '|'
        '┌' -> '+'
        '└' -> '+'
        '╳' -> 'X'
        '░' -> '.'
        '█' -> '#'
        '§' -> 'S'
        '‘' -> '\''
        '’' -> '\''
        '“' -> '"'
        '”' -> '"'
        '–' -> '-'
        '—' -> '-'
        '◐' -> '>'
        '●' -> '*'
        '✖' -> 'X'
        '⊘' -> '#'
        '◌' -> '.'
        '▲' -> '!'
        'ℹ' -> 'i'
        '▎' -> '|'
        '○' -> 'o'
        '◇' -> '-'
        _ -> c

-- | 'asciiChromeOnly' when the glyph set is 'GlyphAscii7', unchanged otherwise.
asciiChromeFor :: GlyphSet -> Text -> Text
asciiChromeFor GlyphAscii7 = asciiChromeOnly
asciiChromeFor _ = id

-- | 'asciiOnly' when the glyph set is 'GlyphAscii7', unchanged otherwise.
asciiFor :: GlyphSet -> Text -> Text
asciiFor GlyphAscii7 = asciiOnly
asciiFor _ = id
