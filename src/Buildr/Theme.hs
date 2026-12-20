{-# LANGUAGE DeriveGeneric #-}
-- |
-- Module      : Buildr.Theme
-- Description : Terminal visual theme contract, semantic roles, contrast checks, and Rasika palette.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Published Theme specification complying with §17 of the Vision Document:
--   * Semantic roles for States, Phases, Diagnostics, and Chrome.
--   * Distinction without colour: themes cannot remove glyph or position differences.
--   * WCAG 2.1 relative luminance and 4.5:1 minimum contrast verification.
--   * Built-in Rasika theme and Plain monochrome fallback.
module Buildr.Theme
  ( -- * Color Representation & Depth
    ColorDepth (..)
  , RgbColor (..)
  , hexColor
  , rgbToAnsi
  , rgbTo256Index
  , rgbToAnsi256
  , semanticRoleToAnsi16
  , renderColorByDepth
  , rgbLuminance
  , contrastRatio
    -- * Theme Specification
  , SemanticRole (..)
  , Theme (..)
    -- * Built-in Themes
  , rasikaTheme
  , plainTheme
  , builtinThemes
  , getThemeByName
    -- * Verification & Preview
  , textBearingRoles
  , checkThemeContrast
  , previewTheme
    -- * TOML Codecs (§17, §18)
  , parseThemeToml
  , renderThemeToml
  , hexOfColor
  , parseSemanticRole
  ) where

import Data.Aeson (FromJSON, FromJSONKey, ToJSON, ToJSONKey)
import Data.Char (digitToInt, isHexDigit)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import Numeric (showHex)

-- | Colour rendering depth supported by the host environment per §17.
data ColorDepth
  = DepthTrueColor24  -- ^ 24-bit direct RGB (16.7 million colours) via \ESC[38;2;R;G;Bm
  | DepthPalette256   -- ^ 8-bit ANSI 256-colour palette via \ESC[38;5;Nm
  | DepthAnsi16       -- ^ Standard 4-bit 16 ANSI high-intensity colours
  | DepthMonochrome   -- ^ No colours (NO_COLOR or plain mode)
  deriving stock (Eq, Show, Generic)

instance ToJSON ColorDepth
instance FromJSON ColorDepth

-- | Truecolor 24-bit RGB color.
data RgbColor = RgbColor
  { rgbRed   :: !Int
  , rgbGreen :: !Int
  , rgbBlue  :: !Int
  } deriving stock (Eq, Show, Generic)

instance ToJSON RgbColor
instance FromJSON RgbColor

-- | Safely parses a hex color string (e.g. \"#A3BE8C\" or \"#2E3440\").
hexColor :: Text -> Maybe RgbColor
hexColor txt =
  let clean = T.unpack (fromMaybe txt (T.stripPrefix "#" txt))
  in if length clean == 6 && all isHexDigit clean
       then case map digitToInt clean of
              [r1, r2, g1, g2, b1, b2] ->
                Just (RgbColor (r1 * 16 + r2) (g1 * 16 + g2) (b1 * 16 + b2))
              _ -> Nothing
       else Nothing

-- | Formats RGB color as VT truecolor escape sequence for foreground text.
rgbToAnsi :: RgbColor -> Text
rgbToAnsi (RgbColor r g b) =
  "\ESC[38;2;" <> T.pack (show r) <> ";" <> T.pack (show g) <> ";" <> T.pack (show b) <> "m"

-- | Converts an RGB color to the closest standard ANSI 256-color palette index (0..255).
-- Matches against the 6x6x6 color cube (indices 16..231) and the 24-step grayscale ramp (232..255).
rgbTo256Index :: RgbColor -> Int
rgbTo256Index (RgbColor r g b)
  -- Pure grayscale optimization: check if components are very close
  | r == g && g == b =
      if r < 8 then 16
      else if r > 248 then 231
      else 232 + round (((fromIntegral r - 8) / 240.0) * 23.0 :: Double)
  | otherwise =
      let cubeR = round ((fromIntegral (max 0 (min 255 r)) / 255.0) * 5.0 :: Double) :: Int
          cubeG = round ((fromIntegral (max 0 (min 255 g)) / 255.0) * 5.0 :: Double) :: Int
          cubeB = round ((fromIntegral (max 0 (min 255 b)) / 255.0) * 5.0 :: Double) :: Int
      in 16 + (36 * cubeR) + (6 * cubeG) + cubeB

-- | Formats an RGB color as an ANSI 256-color escape sequence (\ESC[38;5;Nm).
rgbToAnsi256 :: RgbColor -> Text
rgbToAnsi256 col =
  "\ESC[38;5;" <> T.pack (show (rgbTo256Index col)) <> "m"

-- | High-intensity 16-color ANSI mapping for semantic roles per §17.
semanticRoleToAnsi16 :: SemanticRole -> Text
semanticRoleToAnsi16 = \case
  RoleStateDone          -> "\ESC[92m"    -- Bright Green
  RoleStateDoneDim       -> "\ESC[32m"    -- Normal Green
  RoleStateCompiling     -> "\ESC[96m"    -- Bright Cyan
  RoleStateOverrun       -> "\ESC[93m"    -- Bright Yellow
  RoleStateWaiting       -> "\ESC[90m"    -- Bright Black / Dark Gray
  RoleStateSkipped       -> "\ESC[37m"    -- Normal White
  RoleStateFailed        -> "\ESC[91m"    -- Bright Red
  RoleStateBlocked       -> "\ESC[35m"    -- Normal Magenta
  RoleStateNotReached    -> "\ESC[90m"    -- Dark Gray
  RolePhaseParse         -> "\ESC[94m"    -- Bright Blue
  RolePhaseTypecheck     -> "\ESC[95m"    -- Bright Magenta
  RolePhaseSimplify      -> "\ESC[96m"    -- Bright Cyan
  RolePhaseCodegen       -> "\ESC[92m"    -- Bright Green
  RolePhaseOther         -> "\ESC[37m"    -- Normal White
  RoleDiagError          -> "\ESC[91m"    -- Bright Red
  RoleDiagWarning        -> "\ESC[93m"    -- Bright Yellow
  RoleDiagAdvice         -> "\ESC[94m"    -- Bright Blue
  RoleDiagLabelPrimary   -> "\ESC[91m"    -- Bright Red
  RoleDiagLabelSecondary -> "\ESC[94m"    -- Bright Blue
  RoleDiagCode           -> "\ESC[90m"    -- Dark Gray
  RoleDiagFlag           -> "\ESC[96m"    -- Bright Cyan
  RoleDiagHelp           -> "\ESC[92m"    -- Bright Green
  RoleDiagLink           -> "\ESC[94m"    -- Bright Blue
  RoleDiagGutter         -> "\ESC[90m"    -- Dark Gray
  RoleDiagFrame          -> "\ESC[90m"    -- Dark Gray
  RoleDiagFilename       -> "\ESC[97m"    -- Bright White
  RoleChromeText         -> "\ESC[37m"    -- Normal White
  RoleChromeTextStrong   -> "\ESC[1;97m"  -- Bold Bright White
  RoleChromeMuted        -> "\ESC[90m"    -- Dark Gray
  RoleChromeMutedStrong  -> "\ESC[37m"    -- White
  RoleChromeAccent       -> "\ESC[94m"    -- Bright Blue
  RoleChromeBackground   -> "\ESC[90m"    -- Dark Gray

-- | Emits the appropriate ANSI escape sequence for a color under a specific depth constraint.
renderColorByDepth :: ColorDepth -> RgbColor -> SemanticRole -> Text
renderColorByDepth depth rgb role = case depth of
  DepthMonochrome   -> ""
  DepthAnsi16       -> semanticRoleToAnsi16 role
  DepthPalette256   -> rgbToAnsi256 rgb
  DepthTrueColor24  -> rgbToAnsi rgb

-- | Computes WCAG 2.1 relative luminance for an sRGB component.
channelLuminance :: Int -> Double
channelLuminance c =
  let s = fromIntegral (max 0 (min 255 c)) / 255.0
  in if s <= 0.04045
       then s / 12.92
       else ((s + 0.055) / 1.055) ** 2.4

-- | Computes the relative luminance of an RGB color (0.0 to 1.0).
rgbLuminance :: RgbColor -> Double
rgbLuminance (RgbColor r g b) =
  0.2126 * channelLuminance r + 0.7152 * channelLuminance g + 0.0722 * channelLuminance b

-- | Computes WCAG 2.1 contrast ratio between two colors: (L1 + 0.05) / (L2 + 0.05) >= 1.0.
contrastRatio :: RgbColor -> RgbColor -> Double
contrastRatio c1 c2 =
  let l1 = rgbLuminance c1
      l2 = rgbLuminance c2
      bright = max l1 l2
      dark = min l1 l2
  in (bright + 0.05) / (dark + 0.05)

-- | Semantic roles partitioned per §17.
data SemanticRole
  -- States
  = RoleStateDone
  | RoleStateDoneDim
  | RoleStateCompiling
  | RoleStateOverrun
  | RoleStateWaiting
  | RoleStateSkipped
  | RoleStateFailed
  | RoleStateBlocked
  | RoleStateNotReached
  -- Phases
  | RolePhaseParse
  | RolePhaseTypecheck
  | RolePhaseSimplify
  | RolePhaseCodegen
  | RolePhaseOther
  -- Diagnostics
  | RoleDiagError
  | RoleDiagWarning
  | RoleDiagAdvice
  | RoleDiagLabelPrimary
  | RoleDiagLabelSecondary
  | RoleDiagCode
  | RoleDiagFlag
  | RoleDiagHelp
  | RoleDiagLink
  | RoleDiagGutter
  | RoleDiagFrame
  | RoleDiagFilename
  -- Chrome
  | RoleChromeText
  | RoleChromeTextStrong
  | RoleChromeMuted
  | RoleChromeMutedStrong
  | RoleChromeAccent
  | RoleChromeBackground
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON SemanticRole
instance FromJSON SemanticRole
instance ToJSONKey SemanticRole
instance FromJSONKey SemanticRole

-- | A complete terminal theme with semantic role color assignments.
data Theme = Theme
  { themeName        :: !Text
  , themeDescription :: !Text
  , themeBackground  :: !RgbColor
  , themePalette     :: !(Map SemanticRole RgbColor)
  } deriving stock (Eq, Show, Generic)

instance ToJSON Theme
instance FromJSON Theme

-- | The canonical Bombay-Boyz Rasika theme with rich dark background and distinctive accents.
rasikaTheme :: Theme
rasikaTheme = Theme
  { themeName        = "rasika"
  , themeDescription = "Bombay-Boyz Rasika: high-contrast dark theme with natural saturation"
  , themeBackground  = RgbColor 24 26 31       -- #181A1F
  , themePalette     = Map.fromList
      [ (RoleStateDone,          RgbColor 152 195 121) -- #98C379 soft green
      , (RoleStateDoneDim,       RgbColor 92 118 73)   -- dim green
      , (RoleStateCompiling,     RgbColor 97 175 239)  -- #61AFEF cyan blue
      , (RoleStateOverrun,       RgbColor 229 192 123) -- #E5C07B amber gold
      , (RoleStateWaiting,       RgbColor 171 178 191) -- #ABB2BF light grey
      , (RoleStateSkipped,       RgbColor 198 120 221) -- #C678DD purple
      , (RoleStateFailed,        RgbColor 224 108 117) -- #E06C75 crimson red
      , (RoleStateBlocked,       RgbColor 209 154 102) -- #D19A66 orange
      , (RoleStateNotReached,    RgbColor 92 99 112)   -- #5C6370 slate grey

      , (RolePhaseParse,         RgbColor 86 182 194)  -- teal
      , (RolePhaseTypecheck,     RgbColor 97 175 239)  -- sky blue
      , (RolePhaseSimplify,      RgbColor 198 120 221) -- violet
      , (RolePhaseCodegen,       RgbColor 229 192 123) -- amber
      , (RolePhaseOther,         RgbColor 171 178 191) -- grey

      , (RoleDiagError,          RgbColor 224 108 117)
      , (RoleDiagWarning,        RgbColor 229 192 123)
      , (RoleDiagAdvice,         RgbColor 86 182 194)
      , (RoleDiagLabelPrimary,   RgbColor 255 255 255)
      , (RoleDiagLabelSecondary, RgbColor 171 178 191)
      , (RoleDiagCode,           RgbColor 224 108 117)
      , (RoleDiagFlag,           RgbColor 92 99 112)
      , (RoleDiagHelp,           RgbColor 152 195 121)
      , (RoleDiagLink,           RgbColor 97 175 239)
      , (RoleDiagGutter,         RgbColor 75 82 99)
      , (RoleDiagFrame,          RgbColor 62 68 82)
      , (RoleDiagFilename,       RgbColor 229 192 123)

      , (RoleChromeText,         RgbColor 220 223 228) -- near white
      , (RoleChromeTextStrong,   RgbColor 255 255 255)
      , (RoleChromeMuted,        RgbColor 150 155 165)
      , (RoleChromeMutedStrong,  RgbColor 142 148 158) -- #8E949E (~5.7:1 on #181A1F, audit F-15)
      , (RoleChromeAccent,       RgbColor 97 175 239)
      , (RoleChromeBackground,   RgbColor 24 26 31)
      ]
  }

-- | Plain monochrome theme ensuring distinction without color.
plainTheme :: Theme
plainTheme = Theme
  { themeName        = "plain"
  , themeDescription = "Monochrome plain theme for NO_COLOR and CI pipelines"
  , themeBackground  = RgbColor 0 0 0
  , themePalette     = Map.fromList
      [ (RoleStateDone,          RgbColor 255 255 255)
      , (RoleStateDoneDim,       RgbColor 180 180 180)
      , (RoleStateCompiling,     RgbColor 255 255 255)
      , (RoleStateOverrun,       RgbColor 255 255 255)
      , (RoleStateWaiting,       RgbColor 180 180 180)
      , (RoleStateSkipped,       RgbColor 180 180 180)
      , (RoleStateFailed,        RgbColor 255 255 255)
      , (RoleStateBlocked,       RgbColor 180 180 180)
      , (RoleStateNotReached,    RgbColor 140 140 140)

      , (RolePhaseParse,         RgbColor 255 255 255)
      , (RolePhaseTypecheck,     RgbColor 255 255 255)
      , (RolePhaseSimplify,      RgbColor 255 255 255)
      , (RolePhaseCodegen,       RgbColor 255 255 255)
      , (RolePhaseOther,         RgbColor 180 180 180)

      , (RoleDiagError,          RgbColor 255 255 255)
      , (RoleDiagWarning,        RgbColor 220 220 220)
      , (RoleDiagAdvice,         RgbColor 200 200 200)
      , (RoleDiagLabelPrimary,   RgbColor 255 255 255)
      , (RoleDiagLabelSecondary, RgbColor 180 180 180)
      , (RoleDiagCode,           RgbColor 255 255 255)
      , (RoleDiagFlag,           RgbColor 160 160 160)
      , (RoleDiagHelp,           RgbColor 220 220 220)
      , (RoleDiagLink,           RgbColor 220 220 220)
      , (RoleDiagGutter,         RgbColor 140 140 140)
      , (RoleDiagFrame,          RgbColor 100 100 100)
      , (RoleDiagFilename,       RgbColor 255 255 255)

      , (RoleChromeText,         RgbColor 255 255 255)
      , (RoleChromeTextStrong,   RgbColor 255 255 255)
      , (RoleChromeMuted,        RgbColor 180 180 180)
      , (RoleChromeMutedStrong,  RgbColor 140 140 140)
      , (RoleChromeAccent,       RgbColor 255 255 255)
      , (RoleChromeBackground,   RgbColor 0 0 0)
      ]
  }

-- | List of all registered built-in themes.
builtinThemes :: [Theme]
builtinThemes = [rasikaTheme, plainTheme]

-- | Finds a theme by canonical name.
getThemeByName :: Text -> Maybe Theme
getThemeByName name = case filter (\t -> themeName t == name) builtinThemes of
  (t:_) -> Just t
  []    -> Nothing

-- | Formats a role name cleanly.
roleLabel :: SemanticRole -> Text
roleLabel = \case
  RoleStateDone          -> "state.done"
  RoleStateDoneDim       -> "state.done-dim"
  RoleStateCompiling     -> "state.compiling"
  RoleStateOverrun       -> "state.overrun"
  RoleStateWaiting       -> "state.waiting"
  RoleStateSkipped       -> "state.skipped"
  RoleStateFailed        -> "state.failed"
  RoleStateBlocked       -> "state.blocked"
  RoleStateNotReached    -> "state.not-reached"
  RolePhaseParse         -> "phase.parse"
  RolePhaseTypecheck     -> "phase.typecheck"
  RolePhaseSimplify      -> "phase.simplify"
  RolePhaseCodegen       -> "phase.codegen"
  RolePhaseOther         -> "phase.other"
  RoleDiagError          -> "diag.error"
  RoleDiagWarning        -> "diag.warning"
  RoleDiagAdvice         -> "diag.advice"
  RoleDiagLabelPrimary   -> "diag.label-primary"
  RoleDiagLabelSecondary -> "diag.label-secondary"
  RoleDiagCode           -> "diag.code"
  RoleDiagFlag           -> "diag.flag"
  RoleDiagHelp           -> "diag.help"
  RoleDiagLink           -> "diag.link"
  RoleDiagGutter         -> "diag.gutter"
  RoleDiagFrame          -> "diag.frame"
  RoleDiagFilename       -> "diag.filename"
  RoleChromeText         -> "chrome.text"
  RoleChromeTextStrong   -> "chrome.text-strong"
  RoleChromeMuted        -> "chrome.muted"
  RoleChromeMutedStrong  -> "chrome.muted-strong"
  RoleChromeAccent       -> "chrome.accent"
  RoleChromeBackground   -> "chrome.background"

-- | Centralized inventory of all text-bearing semantic roles checked against
-- WCAG 2.1 AA (minimum 4.5:1 contrast; audit F-15).
textBearingRoles :: [SemanticRole]
textBearingRoles =
  [ RoleChromeText
  , RoleChromeTextStrong
  , RoleChromeMuted
  , RoleChromeMutedStrong
  , RoleChromeAccent
  , RoleDiagError
  , RoleDiagWarning
  , RoleDiagAdvice
  , RoleDiagLabelPrimary
  , RoleDiagLabelSecondary
  , RoleDiagCode
  , RoleDiagHelp
  , RoleDiagLink
  , RoleDiagFilename
  , RoleStateDone
  , RoleStateCompiling
  , RoleStateOverrun
  , RoleStateWaiting
  , RoleStateSkipped
  , RoleStateFailed
  , RoleStateBlocked
  ]

-- | Checks WCAG 2.1 contrast ratio for all text-bearing roles against theme background.
-- Per §17, required minimum contrast is 4.5:1 for readable text roles (audit F-15).
checkThemeContrast :: Theme -> [(Text, Double, Bool)]
checkThemeContrast theme =
  let bg = themeBackground theme
      checkRole r =
        let color = Map.findWithDefault (RgbColor 255 255 255) r (themePalette theme)
            ratio = contrastRatio color bg
            passes = ratio >= 4.5
        in (roleLabel r, ratio, passes)
  in map checkRole textBearingRoles

-- | Generates a terminal preview frame demonstrating all theme roles.
previewTheme :: Theme -> Text
previewTheme theme =
  let bg = themeBackground theme
      colorOf r = Map.findWithDefault (RgbColor 255 255 255) r (themePalette theme)
      paint r str = rgbToAnsi (colorOf r) <> str <> "\ESC[0m"
      hexOf (RgbColor r g b) =
        let pad s = if length s == 1 then "0" ++ s else s
        in "#" <> T.pack (pad (showHex r "") <> pad (showHex g "") <> pad (showHex b ""))
  in T.unlines
       [ "Theme: " <> themeName theme <> " (" <> themeDescription theme <> ")"
       , "Background: " <> hexOf bg
       , "--- States ---"
       , "  " <> paint RoleStateDone "● done" <> "       " <> paint RoleStateCompiling "◐ compiling"
       , "  " <> paint RoleStateOverrun "◐ +3s overrun" <> " " <> paint RoleStateWaiting "○ waiting"
       , "  " <> paint RoleStateSkipped "◇ skipped" <> "    " <> paint RoleStateFailed "✖ failed"
       , "  " <> paint RoleStateBlocked "⊘ blocked" <> "    " <> paint RoleStateNotReached "◌ not reached"
       , "--- Phases ---"
       , "  [" <> paint RolePhaseParse "parse" <> "|"
              <> paint RolePhaseTypecheck "typecheck" <> "|"
              <> paint RolePhaseSimplify "simplify" <> "|"
              <> paint RolePhaseCodegen "codegen" <> "]"
       , "--- Diagnostics ---"
       , "  " <> paint RoleDiagError "error [GHC-12345]" <> " in " <> paint RoleDiagFilename "src/Main.hs:12:4"
       , "  " <> paint RoleDiagWarning "warning [-Wunused-imports]" <> " " <> paint RoleDiagHelp "Consider removing"
       ]

-- | Formats an RGB color into a 6-digit hex string (e.g. \"#A3BE8C\").
hexOfColor :: RgbColor -> Text
hexOfColor (RgbColor r g b) =
  let pad s = if length s == 1 then "0" ++ s else s
  in "#" <> T.pack (pad (showHex r "") <> pad (showHex g "") <> pad (showHex b ""))

-- | Escapes a text value as a TOML basic string body (audit §9.1).
escapeTomlString :: Text -> Text
escapeTomlString = T.concatMap $ \case
  '\\' -> "\\\\"
  '"'  -> "\\\""
  '\n' -> "\\n"
  '\r' -> "\\r"
  '\t' -> "\\t"
  c    -> T.singleton c

-- | Unescapes a TOML basic string body (audit §9.1).
unescapeTomlString :: Text -> Either Text Text
unescapeTomlString = fmap (T.pack . reverse) . go [] . T.unpack
  where
    go acc [] = Right acc
    go acc ('\\':c:rest) = case c of
      '\\' -> go ('\\' : acc) rest
      '"'  -> go ('"'  : acc) rest
      'n'  -> go ('\n' : acc) rest
      'r'  -> go ('\r' : acc) rest
      't'  -> go ('\t' : acc) rest
      _    -> Left ("Invalid TOML escape sequence: \\" <> T.singleton c)
    go _ ['\\'] = Left "Trailing backslash in TOML string"
    go acc (c:rest) = go (c : acc) rest

-- | Purely renders a Theme as a valid TOML document complying with §17.
renderThemeToml :: Theme -> Text
renderThemeToml theme =
  let bgHex = hexOfColor (themeBackground theme)
      renderRoleGroup grp =
        [ "[" <> grp <> "]" ]
        ++ [ T.drop (T.length grp + 1) (roleLabel r) <> " = \"" <> hexOfColor col <> "\""
           | (r, col) <- Map.toList (themePalette theme)
           , (grp <> ".") `T.isPrefixOf` roleLabel r
           ]
  in T.unlines $
       [ "name = \"" <> escapeTomlString (themeName theme) <> "\""
       , "description = \"" <> escapeTomlString (themeDescription theme) <> "\""
       , "background = \"" <> bgHex <> "\""
       , ""
       ]
       ++ renderRoleGroup "state" ++ [""]
       ++ renderRoleGroup "phase" ++ [""]
       ++ renderRoleGroup "diag" ++ [""]
       ++ renderRoleGroup "chrome"

-- | Parses a semantic role from section and key names.
parseSemanticRole :: Text -> Text -> Maybe SemanticRole
parseSemanticRole sec key =
  let full = if T.null sec then key else sec <> "." <> key
      normalized
        | Just k <- T.stripPrefix "states." full      = "state." <> k
        | Just k <- T.stripPrefix "phases." full      = "phase." <> k
        | Just k <- T.stripPrefix "diagnostics." full = "diag." <> k
        | otherwise                                   = full
  in case normalized of
    "state.done"           -> Just RoleStateDone
    "state.done-dim"       -> Just RoleStateDoneDim
    "state.compiling"      -> Just RoleStateCompiling
    "state.overrun"        -> Just RoleStateOverrun
    "state.waiting"        -> Just RoleStateWaiting
    "state.skipped"        -> Just RoleStateSkipped
    "state.failed"         -> Just RoleStateFailed
    "state.blocked"        -> Just RoleStateBlocked
    "state.not-reached"    -> Just RoleStateNotReached
    "phase.parse"          -> Just RolePhaseParse
    "phase.typecheck"      -> Just RolePhaseTypecheck
    "phase.simplify"       -> Just RolePhaseSimplify
    "phase.codegen"        -> Just RolePhaseCodegen
    "phase.other"          -> Just RolePhaseOther
    "diag.error"           -> Just RoleDiagError
    "diag.warning"         -> Just RoleDiagWarning
    "diag.advice"          -> Just RoleDiagAdvice
    "diag.label-primary"   -> Just RoleDiagLabelPrimary
    "diag.label-secondary" -> Just RoleDiagLabelSecondary
    "diag.code"            -> Just RoleDiagCode
    "diag.flag"            -> Just RoleDiagFlag
    "diag.help"            -> Just RoleDiagHelp
    "diag.link"            -> Just RoleDiagLink
    "diag.gutter"          -> Just RoleDiagGutter
    "diag.frame"           -> Just RoleDiagFrame
    "diag.filename"        -> Just RoleDiagFilename
    "chrome.text"          -> Just RoleChromeText
    "chrome.text-strong"   -> Just RoleChromeTextStrong
    "chrome.muted"         -> Just RoleChromeMuted
    "chrome.muted-strong"  -> Just RoleChromeMutedStrong
    "chrome.accent"        -> Just RoleChromeAccent
    "chrome.background"    -> Just RoleChromeBackground
    _                      -> Nothing

-- | Purely parses a Theme from TOML content complying with §17 (audit §9.1).
-- Rejects unknown keys in recognized sections and properly unescapes TOML basic strings.
parseThemeToml :: Text -> Either Text Theme
parseThemeToml input =
  let rawLines = map cleanLine (T.lines input)
      recognizedSections = ["", "theme", "state", "states", "phase", "phases", "diag", "diagnostics", "chrome"]
      cleanLine l =
        let stripped = T.strip l
            copyDouble [] = []
            copyDouble ('\\':c:rest) = '\\' : c : copyDouble rest
            copyDouble ('"':rest) = '"' : stripComment rest
            copyDouble (c:rest) = c : copyDouble rest
            copySingle [] = []
            copySingle ('\'':rest) = '\'' : stripComment rest
            copySingle (c:rest) = c : copySingle rest
            stripComment [] = []
            stripComment ('#':_) = []
            stripComment ('"':rest) = '"' : copyDouble rest
            stripComment ('\'':rest) = '\'' : copySingle rest
            stripComment (c:rest) = c : stripComment rest
        in T.strip (T.pack (stripComment (T.unpack stripped)))

      parseStr s
        | T.isPrefixOf "\"" s && T.isSuffixOf "\"" s && T.length s >= 2 =
            unescapeTomlString (T.drop 1 (T.dropEnd 1 s))
        | T.isPrefixOf "'" s && T.isSuffixOf "'" s && T.length s >= 2 =
            Right (T.drop 1 (T.dropEnd 1 s))
        | otherwise = Right s

      step (curSec, mName, mDesc, mBg, roles) line
        | T.null line = Right (curSec, mName, mDesc, mBg, roles)
        | "[" `T.isPrefixOf` line && "]" `T.isSuffixOf` line =
            let secName = T.strip (T.drop 1 (T.dropEnd 1 line))
            in Right (secName, mName, mDesc, mBg, roles)
        | "=" `T.isInfixOf` line = do
            let (kRaw, vWithEq) = T.breakOn "=" line
                k = T.strip kRaw
                v = T.strip (T.drop 1 vWithEq)
            val <- parseStr v
            case (curSec, k) of
              ("", "name") -> Right (curSec, Just val, mDesc, mBg, roles)
              ("theme", "name") -> Right (curSec, Just val, mDesc, mBg, roles)
              ("", "description") -> Right (curSec, mName, Just val, mBg, roles)
              ("theme", "description") -> Right (curSec, mName, Just val, mBg, roles)
              ("", "background") ->
                case hexColor val of
                  Just col -> Right (curSec, mName, mDesc, Just col, roles)
                  Nothing  -> Left ("Invalid hex background color: " <> val)
              ("theme", "background") ->
                case hexColor val of
                  Just col -> Right (curSec, mName, mDesc, Just col, roles)
                  Nothing  -> Left ("Invalid hex background color: " <> val)
              _ ->
                case parseSemanticRole curSec k of
                  Just role ->
                    case hexColor val of
                      Just col -> Right (curSec, mName, mDesc, mBg, Map.insert role col roles)
                      Nothing  -> Left ("Invalid hex color for role " <> roleLabel role <> ": " <> val)
                  Nothing
                    | curSec `elem` recognizedSections ->
                        Left ("Unknown theme key '" <> k <> "' in section [" <> curSec <> "]")
                    | otherwise ->
                        Right (curSec, mName, mDesc, mBg, roles)
        | otherwise = Left ("Invalid TOML line: " <> line)

      foldResult = foldl (\acc l -> acc >>= \st -> step st l) (Right ("", Nothing, Nothing, Nothing, Map.empty)) rawLines
  in case foldResult of
       Left err -> Left err
       Right (_, mName, mDesc, mBg, roles) ->
         let name = fromMaybe "custom" mName
             desc = fromMaybe "Custom imported theme" mDesc
             bg = fromMaybe (RgbColor 24 26 31) mBg
             baseRoles = themePalette rasikaTheme
             mergedRoles = Map.union roles baseRoles
         in Right Theme
              { themeName        = name
              , themeDescription = desc
              , themeBackground  = bg
              , themePalette     = mergedRoles
              }
