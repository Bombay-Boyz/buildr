{-# LANGUAGE DeriveGeneric #-}

-- |
-- Module      : Buildr.Theme
-- Description : Terminal visual theme contract, semantic roles, contrast checks, and Rasika palette.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Published Theme specification:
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
  , rasikaLightTheme
  , plainTheme
  , builtinThemes
  , getThemeByName
  , allSemanticRoles
  , roleLabel
  , themeColorOf

    -- * Verification & Preview
  , textBearingRoles
  , checkThemeContrast
  , previewTheme

    -- * TOML Codecs
  , parseThemeToml
  , renderThemeToml
  , hexOfColor
  , parseSemanticRole
  ) where

import Data.Aeson (FromJSON, FromJSONKey, ToJSON, ToJSONKey)
import Data.Char (digitToInt, isHexDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import Numeric (showHex)

-- | Colour rendering depth supported by the host environment.
data ColorDepth
  = -- | 24-bit direct RGB (16.7 million colours) via \ESC[38;2;R;G;Bm
    DepthTrueColor24
  | -- | 8-bit ANSI 256-colour palette via \ESC[38;5;Nm
    DepthPalette256
  | -- | Standard 4-bit 16 ANSI high-intensity colours
    DepthAnsi16
  | -- | No colours (NO_COLOR or plain mode)
    DepthMonochrome
  deriving stock (Eq, Show, Generic)

instance ToJSON ColorDepth
instance FromJSON ColorDepth

-- | Truecolor 24-bit RGB color.
data RgbColor = RgbColor
  { rgbRed :: !Int
  , rgbGreen :: !Int
  , rgbBlue :: !Int
  }
  deriving stock (Eq, Show, Generic)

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
      if r < 8
        then 16
        else
          if r > 248
            then 231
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

-- | High-intensity 16-color ANSI mapping for semantic roles.
semanticRoleToAnsi16 :: SemanticRole -> Text
semanticRoleToAnsi16 = \case
  RoleStateDone -> "\ESC[92m" -- Bright Green
  RoleStateDoneDim -> "\ESC[32m" -- Normal Green
  RoleStateCompiling -> "\ESC[96m" -- Bright Cyan
  RoleStateOverrun -> "\ESC[93m" -- Bright Yellow
  RoleStateWaiting -> "\ESC[90m" -- Bright Black / Dark Gray
  RoleStateSkipped -> "\ESC[37m" -- Normal White
  RoleStateFailed -> "\ESC[91m" -- Bright Red
  RoleStateBlocked -> "\ESC[35m" -- Normal Magenta
  RoleStateNotReached -> "\ESC[90m" -- Dark Gray
  RolePhaseParse -> "\ESC[94m" -- Bright Blue
  RolePhaseTypecheck -> "\ESC[95m" -- Bright Magenta
  RolePhaseSimplify -> "\ESC[96m" -- Bright Cyan
  RolePhaseCodegen -> "\ESC[92m" -- Bright Green
  RolePhaseOther -> "\ESC[37m" -- Normal White
  RoleDiagError -> "\ESC[91m" -- Bright Red
  RoleDiagWarning -> "\ESC[93m" -- Bright Yellow
  RoleDiagAdvice -> "\ESC[94m" -- Bright Blue
  RoleDiagLabelPrimary -> "\ESC[91m" -- Bright Red
  RoleDiagLabelSecondary -> "\ESC[94m" -- Bright Blue
  RoleDiagCode -> "\ESC[90m" -- Dark Gray
  RoleDiagFlag -> "\ESC[96m" -- Bright Cyan
  RoleDiagHelp -> "\ESC[92m" -- Bright Green
  RoleDiagLink -> "\ESC[94m" -- Bright Blue
  RoleDiagGutter -> "\ESC[90m" -- Dark Gray
  RoleDiagFrame -> "\ESC[90m" -- Dark Gray
  RoleDiagFilename -> "\ESC[97m" -- Bright White
  RoleChromeText -> "\ESC[37m" -- Normal White
  RoleChromeTextStrong -> "\ESC[1;97m" -- Bold Bright White
  RoleChromeMuted -> "\ESC[90m" -- Dark Gray
  RoleChromeMutedStrong -> "\ESC[37m" -- White
  RoleChromeAccent -> "\ESC[94m" -- Bright Blue
  RoleChromeBackground -> "\ESC[90m" -- Dark Gray
  RoleChromeSurface -> "\ESC[90m"
  RoleChromeRaised -> "\ESC[90m"
  RoleChromeMark -> "\ESC[93m"
  RoleSynType -> "\ESC[95m"
  RoleSynFunction -> "\ESC[94m"
  RoleSynString -> "\ESC[92m"
  RoleSynNumber -> "\ESC[95m"
  RoleSynOperator -> "\ESC[37m"
  RoleSynComment -> "\ESC[90m"

-- | Emits the appropriate ANSI escape sequence for a color under a specific depth constraint.
renderColorByDepth :: ColorDepth -> RgbColor -> SemanticRole -> Text
renderColorByDepth depth rgb role = case depth of
  DepthMonochrome -> ""
  DepthAnsi16 -> semanticRoleToAnsi16 role
  DepthPalette256 -> rgbToAnsi256 rgb
  DepthTrueColor24 -> rgbToAnsi rgb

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

-- | Semantic roles partitioned by purpose.
data SemanticRole
  = -- States
    RoleStateDone
  | RoleStateDoneDim
  | RoleStateCompiling
  | RoleStateOverrun
  | RoleStateWaiting
  | RoleStateSkipped
  | RoleStateFailed
  | RoleStateBlocked
  | RoleStateNotReached
  | -- Phases
    RolePhaseParse
  | RolePhaseTypecheck
  | RolePhaseSimplify
  | RolePhaseCodegen
  | RolePhaseOther
  | -- Diagnostics
    RoleDiagError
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
  | -- Chrome
    RoleChromeText
  | RoleChromeTextStrong
  | RoleChromeMuted
  | RoleChromeMutedStrong
  | RoleChromeAccent
  | RoleChromeBackground
  | RoleChromeSurface
  | RoleChromeRaised
  | RoleChromeMark
  | -- Haskell Syntax
    RoleSynType
  | RoleSynFunction
  | RoleSynString
  | RoleSynNumber
  | RoleSynOperator
  | RoleSynComment
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON SemanticRole
instance FromJSON SemanticRole
instance ToJSONKey SemanticRole
instance FromJSONKey SemanticRole

-- | A complete terminal theme with semantic role color assignments.
data Theme = Theme
  { themeName :: !Text
  , themeDescription :: !Text
  , themeBackground :: !RgbColor
  , themePalette :: !(Map SemanticRole RgbColor)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Theme
instance FromJSON Theme

-- | Canonical list of all 'SemanticRole' values (total).
allSemanticRoles :: [SemanticRole]
allSemanticRoles =
  [ RoleStateDone
  , RoleStateDoneDim
  , RoleStateCompiling
  , RoleStateOverrun
  , RoleStateWaiting
  , RoleStateSkipped
  , RoleStateFailed
  , RoleStateBlocked
  , RoleStateNotReached
  , RolePhaseParse
  , RolePhaseTypecheck
  , RolePhaseSimplify
  , RolePhaseCodegen
  , RolePhaseOther
  , RoleDiagError
  , RoleDiagWarning
  , RoleDiagAdvice
  , RoleDiagLabelPrimary
  , RoleDiagLabelSecondary
  , RoleDiagCode
  , RoleDiagFlag
  , RoleDiagHelp
  , RoleDiagLink
  , RoleDiagGutter
  , RoleDiagFrame
  , RoleDiagFilename
  , RoleChromeText
  , RoleChromeTextStrong
  , RoleChromeMuted
  , RoleChromeMutedStrong
  , RoleChromeAccent
  , RoleChromeBackground
  , RoleChromeSurface
  , RoleChromeRaised
  , RoleChromeMark
  , RoleSynType
  , RoleSynFunction
  , RoleSynString
  , RoleSynNumber
  , RoleSynOperator
  , RoleSynComment
  ]

-- | Looks up a role's color in a 'Theme', falling back to 'RoleChromeText' or
-- white (or black on light backgrounds) if omitted.
themeColorOf :: Theme -> SemanticRole -> RgbColor
themeColorOf theme role =
  Map.findWithDefault fallback role (themePalette theme)
 where
  fallback =
    if rgbLuminance (themeBackground theme) > 0.5
      then RgbColor 0x23 0x1A 0x33
      else RgbColor 0xED 0xE7 0xF5

-- | Built-in custom dark theme (default).
rasikaTheme :: Theme
rasikaTheme =
  Theme
    { themeName = "rasika"
    , themeDescription = "Custom dark theme: plum-ink ground with saffron, violet, cardamom, and chili accents"
    , themeBackground = RgbColor 0x17 0x11 0x1F -- Ink #17111F
    , themePalette =
        Map.fromList
          [ (RoleStateDone, RgbColor 0x7C 0xC4 0x9A) -- Cardamom #7CC49A
          , (RoleStateDoneDim, RgbColor 0x93 0x88 0xA7) -- SynComment #9388A7
          , (RoleStateCompiling, RgbColor 0x6F 0xB1 0xE8) -- Indigo #6FB1E8
          , (RoleStateOverrun, RgbColor 0xF4 0xB0 0x3E) -- Saffron #F4B03E
          , (RoleStateWaiting, RgbColor 0x9C 0x90 0xB3) -- Muted #9C90B3
          , (RoleStateSkipped, RgbColor 0x9B 0x7B 0xE0) -- Violet #9B7BE0
          , (RoleStateFailed, RgbColor 0xF0 0x64 0x6E) -- Chili #F0646E
          , (RoleStateBlocked, RgbColor 0xF4 0xB0 0x3E) -- Saffron #F4B03E
          , (RoleStateNotReached, RgbColor 0x78 0x6E 0x87) -- LineStrong #786E87
          , (RolePhaseParse, RgbColor 0x6F 0xB1 0xE8) -- Indigo #6FB1E8
          , (RolePhaseTypecheck, RgbColor 0x9B 0x7B 0xE0) -- Violet #9B7BE0
          , (RolePhaseSimplify, RgbColor 0xEE 0x8F 0xB5) -- Lotus #EE8FB5
          , (RolePhaseCodegen, RgbColor 0x7C 0xC4 0x9A) -- Cardamom #7CC49A
          , (RolePhaseOther, RgbColor 0xBD 0xB1 0xD6) -- SynOperator #BDB1D6
          , (RoleDiagError, RgbColor 0xF0 0x64 0x6E) -- Chili #F0646E
          , (RoleDiagWarning, RgbColor 0xF4 0xB0 0x3E) -- Saffron #F4B03E
          , (RoleDiagAdvice, RgbColor 0x6F 0xB1 0xE8) -- Indigo #6FB1E8
          , (RoleDiagLabelPrimary, RgbColor 0xED 0xE7 0xF5) -- Text #EDE7F5
          , (RoleDiagLabelSecondary, RgbColor 0xBD 0xB1 0xD6) -- SynOperator #BDB1D6
          , (RoleDiagCode, RgbColor 0xF0 0x64 0x6E) -- Chili #F0646E
          , (RoleDiagFlag, RgbColor 0x93 0x88 0xA7) -- SynComment #9388A7
          , (RoleDiagHelp, RgbColor 0x7C 0xC4 0x9A) -- Cardamom #7CC49A
          , (RoleDiagLink, RgbColor 0x6F 0xB1 0xE8) -- Indigo #6FB1E8
          , (RoleDiagGutter, RgbColor 0x78 0x6E 0x87) -- LineStrong #786E87
          , (RoleDiagFrame, RgbColor 0x3A 0x2F 0x4D) -- Line #3A2F4D
          , (RoleDiagFilename, RgbColor 0xF4 0xB0 0x3E) -- Saffron #F4B03E
          , (RoleChromeText, RgbColor 0xED 0xE7 0xF5) -- Text #EDE7F5
          , (RoleChromeTextStrong, RgbColor 0xED 0xE7 0xF5) -- Text #EDE7F5 (bold)
          , (RoleChromeMuted, RgbColor 0x9C 0x90 0xB3) -- Muted #9C90B3
          , (RoleChromeMutedStrong, RgbColor 0xBD 0xB1 0xD6) -- SynOperator #BDB1D6
          , (RoleChromeAccent, RgbColor 0x9B 0x7B 0xE0) -- Violet #9B7BE0
          , (RoleChromeBackground, RgbColor 0x17 0x11 0x1F) -- Ink #17111F
          , (RoleChromeSurface, RgbColor 0x1F 0x18 0x29) -- Surface #1F1829
          , (RoleChromeRaised, RgbColor 0x2A 0x21 0x38) -- Raised #2A2138
          , (RoleChromeMark, RgbColor 0xF4 0xB0 0x3E) -- SaffronMark #F4B03E
          , (RoleSynType, RgbColor 0xB3 0x9B 0xEF) -- SynType #B39BEF
          , (RoleSynFunction, RgbColor 0x7D 0xB7 0xEE) -- SynFunction #7DB7EE
          , (RoleSynString, RgbColor 0x86 0xCB 0xA2) -- SynString #86CBA2
          , (RoleSynNumber, RgbColor 0xEE 0x8F 0xB5) -- SynNumber #EE8FB5
          , (RoleSynOperator, RgbColor 0xBD 0xB1 0xD6) -- SynOperator #BDB1D6
          , (RoleSynComment, RgbColor 0x93 0x88 0xA7) -- SynComment #9388A7
          ]
    }

-- | Built-in custom light theme using AA-tuned inks for all text-bearing roles.
rasikaLightTheme :: Theme
rasikaLightTheme =
  Theme
    { themeName = "rasika-light"
    , themeDescription = "Custom light theme: soft lavender ground with AA-tuned violet, saffron, cardamom, and chili inks"
    , themeBackground = RgbColor 0xF8 0xF5 0xFC -- Ink #F8F5FC
    , themePalette =
        Map.fromList
          [ (RoleStateDone, RgbColor 0x28 0x76 0x4D) -- CardamomInk #28764D
          , (RoleStateDoneDim, RgbColor 0x6E 0x64 0x83) -- SynComment #6E6483
          , (RoleStateCompiling, RgbColor 0x25 0x63 0xB0) -- Indigo #2563B0
          , (RoleStateOverrun, RgbColor 0x9C 0x58 0x00) -- SaffronInk #9C5800
          , (RoleStateWaiting, RgbColor 0x6B 0x5F 0x82) -- Muted #6B5F82
          , (RoleStateSkipped, RgbColor 0x6A 0x44 0xB8) -- Violet #6A44B8
          , (RoleStateFailed, RgbColor 0xBE 0x37 0x41) -- Chili #BE3741
          , (RoleStateBlocked, RgbColor 0x9C 0x58 0x00) -- SaffronInk #9C5800
          , (RoleStateNotReached, RgbColor 0x88 0x7E 0x97) -- LineStrong #887E97
          , (RolePhaseParse, RgbColor 0x25 0x63 0xB0) -- Indigo #2563B0
          , (RolePhaseTypecheck, RgbColor 0x6A 0x44 0xB8) -- Violet #6A44B8
          , (RolePhaseSimplify, RgbColor 0xB9 0x3D 0x74) -- Lotus #B93D74
          , (RolePhaseCodegen, RgbColor 0x28 0x76 0x4D) -- CardamomInk #28764D
          , (RolePhaseOther, RgbColor 0x5A 0x4C 0x73) -- SynOperator #5A4C73
          , (RoleDiagError, RgbColor 0xBE 0x37 0x41) -- Chili #BE3741
          , (RoleDiagWarning, RgbColor 0x9C 0x58 0x00) -- SaffronInk #9C5800
          , (RoleDiagAdvice, RgbColor 0x25 0x63 0xB0) -- Indigo #2563B0
          , (RoleDiagLabelPrimary, RgbColor 0x23 0x1A 0x33) -- Text #231A33
          , (RoleDiagLabelSecondary, RgbColor 0x5A 0x4C 0x73) -- SynOperator #5A4C73
          , (RoleDiagCode, RgbColor 0xBE 0x37 0x41) -- Chili #BE3741
          , (RoleDiagFlag, RgbColor 0x6E 0x64 0x83) -- SynComment #6E6483
          , (RoleDiagHelp, RgbColor 0x28 0x76 0x4D) -- CardamomInk #28764D
          , (RoleDiagLink, RgbColor 0x25 0x63 0xB0) -- Indigo #2563B0
          , (RoleDiagGutter, RgbColor 0x88 0x7E 0x97) -- LineStrong #887E97
          , (RoleDiagFrame, RgbColor 0xDD 0xD3 0xEC) -- Line #DDD3EC
          , (RoleDiagFilename, RgbColor 0x9C 0x58 0x00) -- SaffronInk #9C5800
          , (RoleChromeText, RgbColor 0x23 0x1A 0x33) -- Text #231A33
          , (RoleChromeTextStrong, RgbColor 0x23 0x1A 0x33) -- Text #231A33 (bold)
          , (RoleChromeMuted, RgbColor 0x6B 0x5F 0x82) -- Muted #6B5F82
          , (RoleChromeMutedStrong, RgbColor 0x5A 0x4C 0x73) -- SynOperator #5A4C73
          , (RoleChromeAccent, RgbColor 0x6A 0x44 0xB8) -- Violet #6A44B8
          , (RoleChromeBackground, RgbColor 0xF8 0xF5 0xFC) -- Ink #F8F5FC
          , (RoleChromeSurface, RgbColor 0xFF 0xFF 0xFF) -- Surface #FFFFFF
          , (RoleChromeRaised, RgbColor 0xEF 0xE9 0xF7) -- Raised #EFE9F7
          , (RoleChromeMark, RgbColor 0xB7 0x77 0x0A) -- SaffronMark #B7770A
          , (RoleSynType, RgbColor 0x6A 0x44 0xB8) -- SynType #6A44B8
          , (RoleSynFunction, RgbColor 0x1F 0x5F 0xAE) -- SynFunction #1F5FAE
          , (RoleSynString, RgbColor 0x28 0x76 0x4D) -- SynString #28764D
          , (RoleSynNumber, RgbColor 0xB3 0x30 0x6B) -- SynNumber #B3306B
          , (RoleSynOperator, RgbColor 0x5A 0x4C 0x73) -- SynOperator #5A4C73
          , (RoleSynComment, RgbColor 0x6E 0x64 0x83) -- SynComment #6E6483
          ]
    }

-- | Plain monochrome theme ensuring distinction without color.
plainTheme :: Theme
plainTheme =
  Theme
    { themeName = "plain"
    , themeDescription = "Monochrome plain theme for NO_COLOR and CI pipelines"
    , themeBackground = RgbColor 0 0 0
    , themePalette =
        Map.fromList
          [ (RoleStateDone, RgbColor 255 255 255)
          , (RoleStateDoneDim, RgbColor 180 180 180)
          , (RoleStateCompiling, RgbColor 255 255 255)
          , (RoleStateOverrun, RgbColor 255 255 255)
          , (RoleStateWaiting, RgbColor 180 180 180)
          , (RoleStateSkipped, RgbColor 180 180 180)
          , (RoleStateFailed, RgbColor 255 255 255)
          , (RoleStateBlocked, RgbColor 180 180 180)
          , (RoleStateNotReached, RgbColor 140 140 140)
          , (RolePhaseParse, RgbColor 255 255 255)
          , (RolePhaseTypecheck, RgbColor 255 255 255)
          , (RolePhaseSimplify, RgbColor 255 255 255)
          , (RolePhaseCodegen, RgbColor 255 255 255)
          , (RolePhaseOther, RgbColor 180 180 180)
          , (RoleDiagError, RgbColor 255 255 255)
          , (RoleDiagWarning, RgbColor 220 220 220)
          , (RoleDiagAdvice, RgbColor 200 200 200)
          , (RoleDiagLabelPrimary, RgbColor 255 255 255)
          , (RoleDiagLabelSecondary, RgbColor 180 180 180)
          , (RoleDiagCode, RgbColor 255 255 255)
          , (RoleDiagFlag, RgbColor 160 160 160)
          , (RoleDiagHelp, RgbColor 220 220 220)
          , (RoleDiagLink, RgbColor 220 220 220)
          , (RoleDiagGutter, RgbColor 140 140 140)
          , (RoleDiagFrame, RgbColor 100 100 100)
          , (RoleDiagFilename, RgbColor 255 255 255)
          , (RoleChromeText, RgbColor 255 255 255)
          , (RoleChromeTextStrong, RgbColor 255 255 255)
          , (RoleChromeMuted, RgbColor 180 180 180)
          , (RoleChromeMutedStrong, RgbColor 140 140 140)
          , (RoleChromeAccent, RgbColor 255 255 255)
          , (RoleChromeBackground, RgbColor 0 0 0)
          , (RoleChromeSurface, RgbColor 0 0 0)
          , (RoleChromeRaised, RgbColor 40 40 40)
          , (RoleChromeMark, RgbColor 255 255 255)
          , (RoleSynType, RgbColor 255 255 255)
          , (RoleSynFunction, RgbColor 255 255 255)
          , (RoleSynString, RgbColor 220 220 220)
          , (RoleSynNumber, RgbColor 220 220 220)
          , (RoleSynOperator, RgbColor 200 200 200)
          , (RoleSynComment, RgbColor 150 150 150)
          ]
    }

-- | List of all registered built-in themes.
builtinThemes :: [Theme]
builtinThemes = [rasikaTheme, rasikaLightTheme, plainTheme]

-- | Finds a theme by canonical name.
getThemeByName :: Text -> Maybe Theme
getThemeByName name = case filter (\t -> themeName t == name) builtinThemes of
  (t : _) -> Just t
  [] -> Nothing

-- | Formats a role name cleanly.
roleLabel :: SemanticRole -> Text
roleLabel = \case
  RoleStateDone -> "state.done"
  RoleStateDoneDim -> "state.done-dim"
  RoleStateCompiling -> "state.compiling"
  RoleStateOverrun -> "state.overrun"
  RoleStateWaiting -> "state.waiting"
  RoleStateSkipped -> "state.skipped"
  RoleStateFailed -> "state.failed"
  RoleStateBlocked -> "state.blocked"
  RoleStateNotReached -> "state.not-reached"
  RolePhaseParse -> "phase.parse"
  RolePhaseTypecheck -> "phase.typecheck"
  RolePhaseSimplify -> "phase.simplify"
  RolePhaseCodegen -> "phase.codegen"
  RolePhaseOther -> "phase.other"
  RoleDiagError -> "diag.error"
  RoleDiagWarning -> "diag.warning"
  RoleDiagAdvice -> "diag.advice"
  RoleDiagLabelPrimary -> "diag.label-primary"
  RoleDiagLabelSecondary -> "diag.label-secondary"
  RoleDiagCode -> "diag.code"
  RoleDiagFlag -> "diag.flag"
  RoleDiagHelp -> "diag.help"
  RoleDiagLink -> "diag.link"
  RoleDiagGutter -> "diag.gutter"
  RoleDiagFrame -> "diag.frame"
  RoleDiagFilename -> "diag.filename"
  RoleChromeText -> "chrome.text"
  RoleChromeTextStrong -> "chrome.text-strong"
  RoleChromeMuted -> "chrome.muted"
  RoleChromeMutedStrong -> "chrome.muted-strong"
  RoleChromeAccent -> "chrome.accent"
  RoleChromeBackground -> "chrome.background"
  RoleChromeSurface -> "chrome.surface"
  RoleChromeRaised -> "chrome.raised"
  RoleChromeMark -> "chrome.mark"
  RoleSynType -> "syn.type"
  RoleSynFunction -> "syn.function"
  RoleSynString -> "syn.string"
  RoleSynNumber -> "syn.number"
  RoleSynOperator -> "syn.operator"
  RoleSynComment -> "syn.comment"

-- | Centralized inventory of all text-bearing semantic roles checked against
-- WCAG 2.1 AA (minimum 4.5:1 contrast).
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
-- Required minimum contrast is 4.5:1 for readable text roles (WCAG 2.1 AA).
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
        , "  ["
            <> paint RolePhaseParse "parse"
            <> "|"
            <> paint RolePhaseTypecheck "typecheck"
            <> "|"
            <> paint RolePhaseSimplify "simplify"
            <> "|"
            <> paint RolePhaseCodegen "codegen"
            <> "]"
        , "--- Diagnostics ---"
        , "  " <> paint RoleDiagError "error [GHC-12345]" <> " in " <> paint RoleDiagFilename "src/Main.hs:12:4"
        , "  " <> paint RoleDiagWarning "warning [-Wunused-imports]" <> " " <> paint RoleDiagHelp "Consider removing"
        ]

-- | Formats an RGB color into a 6-digit hex string (e.g. \"#A3BE8C\").
hexOfColor :: RgbColor -> Text
hexOfColor (RgbColor r g b) =
  let pad s = if length s == 1 then "0" ++ s else s
   in "#" <> T.pack (pad (showHex r "") <> pad (showHex g "") <> pad (showHex b ""))

-- | Escapes a text value as a TOML basic string body.
escapeTomlString :: Text -> Text
escapeTomlString = T.concatMap $ \case
  '\\' -> "\\\\"
  '"' -> "\\\""
  '\n' -> "\\n"
  '\r' -> "\\r"
  '\t' -> "\\t"
  c -> T.singleton c

-- | Unescapes a TOML basic string body.
unescapeTomlString :: Text -> Either Text Text
unescapeTomlString = fmap (T.pack . reverse) . go [] . T.unpack
 where
  go acc [] = Right acc
  go acc ('\\' : c : rest) = case c of
    '\\' -> go ('\\' : acc) rest
    '"' -> go ('"' : acc) rest
    'n' -> go ('\n' : acc) rest
    'r' -> go ('\r' : acc) rest
    't' -> go ('\t' : acc) rest
    _ -> Left ("Invalid TOML escape sequence: \\" <> T.singleton c)
  go _ ['\\'] = Left "Trailing backslash in TOML string"
  go acc (c : rest) = go (c : acc) rest

-- | Purely renders a Theme as a valid TOML document.
renderThemeToml :: Theme -> Text
renderThemeToml theme =
  let bgHex = hexOfColor (themeBackground theme)
      renderRoleGroup grp =
        ("[" <> grp <> "]")
          : [ T.drop (T.length grp + 1) (roleLabel r) <> " = \"" <> hexOfColor col <> "\""
            | (r, col) <- Map.toList (themePalette theme)
            , (grp <> ".") `T.isPrefixOf` roleLabel r
            ]
   in T.unlines $
        [ "name = \"" <> escapeTomlString (themeName theme) <> "\""
        , "description = \"" <> escapeTomlString (themeDescription theme) <> "\""
        , "background = \"" <> bgHex <> "\""
        , ""
        ]
          ++ renderRoleGroup "state"
          ++ [""]
          ++ renderRoleGroup "phase"
          ++ [""]
          ++ renderRoleGroup "diag"
          ++ [""]
          ++ renderRoleGroup "chrome"
          ++ [""]
          ++ renderRoleGroup "syn"

-- | Parses a semantic role from section and key names.
parseSemanticRole :: Text -> Text -> Maybe SemanticRole
parseSemanticRole sec key =
  let full = if T.null sec then key else sec <> "." <> key
      normalized
        | Just k <- T.stripPrefix "states." full = "state." <> k
        | Just k <- T.stripPrefix "phases." full = "phase." <> k
        | Just k <- T.stripPrefix "diagnostics." full = "diag." <> k
        | otherwise = full
   in case normalized of
        "state.done" -> Just RoleStateDone
        "state.done-dim" -> Just RoleStateDoneDim
        "state.compiling" -> Just RoleStateCompiling
        "state.overrun" -> Just RoleStateOverrun
        "state.waiting" -> Just RoleStateWaiting
        "state.skipped" -> Just RoleStateSkipped
        "state.failed" -> Just RoleStateFailed
        "state.blocked" -> Just RoleStateBlocked
        "state.not-reached" -> Just RoleStateNotReached
        "phase.parse" -> Just RolePhaseParse
        "phase.typecheck" -> Just RolePhaseTypecheck
        "phase.simplify" -> Just RolePhaseSimplify
        "phase.codegen" -> Just RolePhaseCodegen
        "phase.other" -> Just RolePhaseOther
        "diag.error" -> Just RoleDiagError
        "diag.warning" -> Just RoleDiagWarning
        "diag.advice" -> Just RoleDiagAdvice
        "diag.label-primary" -> Just RoleDiagLabelPrimary
        "diag.label-secondary" -> Just RoleDiagLabelSecondary
        "diag.code" -> Just RoleDiagCode
        "diag.flag" -> Just RoleDiagFlag
        "diag.help" -> Just RoleDiagHelp
        "diag.link" -> Just RoleDiagLink
        "diag.gutter" -> Just RoleDiagGutter
        "diag.frame" -> Just RoleDiagFrame
        "diag.filename" -> Just RoleDiagFilename
        "chrome.text" -> Just RoleChromeText
        "chrome.text-strong" -> Just RoleChromeTextStrong
        "chrome.muted" -> Just RoleChromeMuted
        "chrome.muted-strong" -> Just RoleChromeMutedStrong
        "chrome.accent" -> Just RoleChromeAccent
        "chrome.background" -> Just RoleChromeBackground
        "chrome.surface" -> Just RoleChromeSurface
        "chrome.raised" -> Just RoleChromeRaised
        "chrome.mark" -> Just RoleChromeMark
        "syn.type" -> Just RoleSynType
        "syn.function" -> Just RoleSynFunction
        "syn.string" -> Just RoleSynString
        "syn.number" -> Just RoleSynNumber
        "syn.operator" -> Just RoleSynOperator
        "syn.comment" -> Just RoleSynComment
        _ -> Nothing

-- | Purely parses a Theme from TOML content.
-- Rejects unknown keys in recognized sections and properly unescapes TOML basic strings.
parseThemeToml :: Text -> Either Text Theme
parseThemeToml input =
  let rawLines = map cleanLine (T.lines input)
      recognizedSections = ["", "theme", "state", "states", "phase", "phases", "diag", "diagnostics", "chrome", "syn"]
      cleanLine l =
        let stripped = T.strip l
            copyDouble [] = []
            copyDouble ('\\' : c : rest) = '\\' : c : copyDouble rest
            copyDouble ('"' : rest) = '"' : stripComment rest
            copyDouble (c : rest) = c : copyDouble rest
            copySingle [] = []
            copySingle ('\'' : rest) = '\'' : stripComment rest
            copySingle (c : rest) = c : copySingle rest
            stripComment [] = []
            stripComment ('#' : _) = []
            stripComment ('"' : rest) = '"' : copyDouble rest
            stripComment ('\'' : rest) = '\'' : copySingle rest
            stripComment (c : rest) = c : stripComment rest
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
                  Nothing -> Left ("Invalid hex background color: " <> val)
              ("theme", "background") ->
                case hexColor val of
                  Just col -> Right (curSec, mName, mDesc, Just col, roles)
                  Nothing -> Left ("Invalid hex background color: " <> val)
              _ ->
                case parseSemanticRole curSec k of
                  Just role ->
                    case hexColor val of
                      Just col -> Right (curSec, mName, mDesc, mBg, Map.insert role col roles)
                      Nothing -> Left ("Invalid hex color for role " <> roleLabel role <> ": " <> val)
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
              bg = fromMaybe (themeBackground rasikaTheme) mBg
              baseRoles = themePalette rasikaTheme
              mergedRoles = Map.union roles baseRoles
           in Right
                Theme
                  { themeName = name
                  , themeDescription = desc
                  , themeBackground = bg
                  , themePalette = mergedRoles
                  }
