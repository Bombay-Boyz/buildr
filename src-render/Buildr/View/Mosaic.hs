-- |
-- Module      : Buildr.View.Mosaic
-- Description : Compact Mosaic view renderer.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.View.Mosaic
  ( renderMosaicView
  , renderMosaicViewThemed
  , renderMosaicViewWithDims
  , renderMosaicViewWithDimsThemed
  , renderMosaicViewWithDimsAndCaps
  , renderMosaicViewWithDuration
  ) where

import Buildr.Caps (TerminalCaps (tcGlyphSet), TerminalDimensions (tdCols), defaultCaps, defaultDimensions)
import Buildr.Grammar (GlyphSet (GlyphAscii7), asciiFor, stateGlyphForSet)
import Buildr.Model (BuildModel (bmUnits), ModuleInfo (miStatus), ModuleStatus (ModDone), UnitInfo (uiModules))
import Buildr.Theme (SemanticRole (RoleChromeAccent), Theme, rasikaTheme)
import Buildr.View.Common (paintBoldWithCaps, paintRoleWithCaps, roleForVisual, statusToVisual)
import Buildr.Width (visibleWidth)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map (elems)
import Data.Text (Text)
import Data.Text qualified as T (concat, pack, unlines)

-- | Renders the Mosaic view adapted to dynamic terminal dimensions.
renderMosaicViewWithDims :: TerminalDimensions -> BuildModel -> Text
renderMosaicViewWithDims = renderMosaicViewWithDimsThemed rasikaTheme

-- | Renders the Mosaic view adapted to dynamic terminal dimensions and explicit theme.
renderMosaicViewWithDimsThemed :: Theme -> TerminalDimensions -> BuildModel -> Text
renderMosaicViewWithDimsThemed = renderMosaicViewWithDimsAndCaps defaultCaps

-- | Chunks @(text, width)@ cells by rendered terminal width.
chunkCellsByWidth :: Int -> [(Text, Int)] -> [[(Text, Int)]]
chunkCellsByWidth _ [] = []
chunkCellsByWidth limit xs = go (max 1 limit) [] 0 xs
 where
  go _ [] _ [] = []
  go _ acc _ [] = [reverse acc]
  go lim acc curW (item@(_, w) : rest)
    | not (null acc) && curW + w > lim = reverse acc : go lim [item] w rest
    | otherwise = go lim (item : acc) (curW + w) rest

-- | Renders the Mosaic view chunked by rendered terminal cell width so
-- multi-char ASCII glyphs like @[O]@ never overflow @tdCols@.
renderMosaicViewWithDimsAndCaps :: TerminalCaps -> Theme -> TerminalDimensions -> BuildModel -> Text
renderMosaicViewWithDimsAndCaps caps theme dims model
  | tdCols dims <= 0 = ""
  | otherwise =
      let allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
          cellForMod m =
            let vState = statusToVisual (miStatus m)
                ch = asciiFor (tcGlyphSet caps) (stateGlyphForSet (tcGlyphSet caps) vState)
                role = roleForVisual vState
             in (paintRoleWithCaps caps theme role ch, visibleWidth ch)
          cells = map cellForMod allMods
          maxRowWidth = max 1 (tdCols dims - 6)
          chunkedLines = map (T.concat . map fst) (chunkCellsByWidth maxRowWidth cells)
          header = paintBoldWithCaps caps theme RoleChromeAccent "buildr mosaic:"
       in if null chunkedLines
            then header <> " []"
            else T.unlines (header : map (\l -> "  [" <> l <> "]") chunkedLines)

-- | Renders the Mosaic view with an optional duration channel:
-- when a positive reference median duration (ms) is given, completed modules
-- encode their duration relative to that median via block height (@▁@..@█@, or
-- ASCII @._-=+*#%@) while non-completed modules keep their state glyph.
renderMosaicViewWithDuration :: TerminalCaps -> Theme -> TerminalDimensions -> Maybe Int64 -> BuildModel -> Text
renderMosaicViewWithDuration caps theme dims mMedianMs model
  | tdCols dims <= 0 = ""
  | otherwise =
      let gs = tcGlyphSet caps
          levels = case gs of
            GlyphAscii7 -> "._-=+*#%" :: String
            _ -> "▁▂▃▄▅▆▇█"
          heightGlyph ms refMs =
            let ratio = fromIntegral (max 0 ms) / fromIntegral refMs :: Double
                idx = max 0 (min (length levels - 1) (floor (ratio * 4.0) :: Int))
             in case drop idx levels of
                  (c : _) -> T.pack [c]
                  [] -> "?"
          allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
          cellForMod m =
            let vState = statusToVisual (miStatus m)
                ch = case (miStatus m, mMedianMs) of
                  (ModDone ms _, Just refMs) | refMs > 0 -> heightGlyph ms refMs
                  _ -> asciiFor gs (stateGlyphForSet gs vState)
                role = roleForVisual vState
             in (paintRoleWithCaps caps theme role ch, visibleWidth ch)
          cells = map cellForMod allMods
          maxRowWidth = max 1 (tdCols dims - 6)
          chunkedLines = map (T.concat . map fst) (chunkCellsByWidth maxRowWidth cells)
          header = paintBoldWithCaps caps theme RoleChromeAccent "buildr mosaic:"
       in if null chunkedLines
            then header <> " []"
            else T.unlines (header : map (\l -> "  [" <> l <> "]") chunkedLines)

-- | Renders the Mosaic view with default terminal dimensions.
renderMosaicView :: BuildModel -> Text
renderMosaicView = renderMosaicViewWithDims defaultDimensions

-- | Renders the Mosaic view with explicit theme and default terminal dimensions.
renderMosaicViewThemed :: Theme -> BuildModel -> Text
renderMosaicViewThemed theme = renderMosaicViewWithDimsThemed theme defaultDimensions
