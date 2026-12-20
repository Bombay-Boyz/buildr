-- |
-- Module      : Buildr.View.Mosaic
-- Description : Compact Mosaic view renderer (§12.3).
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
  ) where

import Buildr.Caps ( TerminalCaps(tcGlyphSet), TerminalDimensions(tdCols), defaultCaps, defaultDimensions )
import Buildr.Grammar ( asciiFor, stateGlyphForSet )
import Buildr.Model ( BuildModel(bmUnits), ModuleInfo(miStatus), UnitInfo(uiModules) )
import Buildr.Theme ( SemanticRole(RoleChromeAccent), Theme, rasikaTheme )
import Buildr.View.Common ( paintBoldWithCaps, paintRoleWithCaps, roleForVisual, statusToVisual )
import Buildr.Width ( visibleWidth )
import qualified Data.Map.Strict as Map ( elems )
import Data.Text ( Text )
import qualified Data.Text as T ( concat, unlines )

-- | Renders the Mosaic view adapted to dynamic terminal dimensions (§12.3, §19, §20).
renderMosaicViewWithDims :: TerminalDimensions -> BuildModel -> Text
renderMosaicViewWithDims = renderMosaicViewWithDimsThemed rasikaTheme

-- | Renders the Mosaic view adapted to dynamic terminal dimensions and explicit theme (§12.3, §17).
renderMosaicViewWithDimsThemed :: Theme -> TerminalDimensions -> BuildModel -> Text
renderMosaicViewWithDimsThemed = renderMosaicViewWithDimsAndCaps defaultCaps

-- | Renders the Mosaic view chunked by rendered terminal cell width so
-- multi-char ASCII glyphs like @[O]@ never overflow @tdCols@ (audit F-17).
renderMosaicViewWithDimsAndCaps :: TerminalCaps -> Theme -> TerminalDimensions -> BuildModel -> Text
renderMosaicViewWithDimsAndCaps caps theme dims model =
  let allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
      cellForMod m =
        let vState = statusToVisual (miStatus m)
            ch = asciiFor (tcGlyphSet caps) (stateGlyphForSet (tcGlyphSet caps) vState)
            role = roleForVisual vState
        in (paintRoleWithCaps caps theme role ch, visibleWidth ch)
      cells = map cellForMod allMods
      maxRowWidth = max 3 (tdCols dims - 6)
      chunkedLines = map (T.concat . map fst) (chunkByWidth maxRowWidth cells)
      header = paintBoldWithCaps caps theme RoleChromeAccent "buildr mosaic:"
  in if null chunkedLines
       then header <> " []"
       else T.unlines (header : map (\l -> "  [" <> l <> "]") chunkedLines)
  where
    chunkByWidth _ [] = []
    chunkByWidth limit xs = go limit [] 0 xs
      where
        go _ [] _ [] = []
        go _ acc _ [] = [reverse acc]
        go lim acc curW (item@(_, w) : rest)
          | not (null acc) && curW + w > lim = reverse acc : go lim [item] w rest
          | otherwise                        = go lim (item : acc) (curW + w) rest

-- | Renders the Mosaic view with default terminal dimensions (§12.3).
renderMosaicView :: BuildModel -> Text
renderMosaicView = renderMosaicViewWithDims defaultDimensions

-- | Renders the Mosaic view with explicit theme and default terminal dimensions.
renderMosaicViewThemed :: Theme -> BuildModel -> Text
renderMosaicViewThemed theme = renderMosaicViewWithDimsThemed theme defaultDimensions
