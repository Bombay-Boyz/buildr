-- |
-- Module      : Buildr.View.Zen
-- Description : Single-line Zen view renderer (§12.2).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.View.Zen
  ( renderZenView
  , renderZenViewThemed
  , renderZenViewWithCaps
  ) where

import Buildr.Caps (TerminalCaps (tcGlyphSet), defaultCaps)
import Buildr.Event (DiagnosticPayload (diagSeverity), DiagnosticSeverity (..), ModuleName (..))
import Buildr.Grammar (VisualState (VisCompiling, VisFailed), defaultBarWidth, stateGlyphForSet)
import Buildr.Model
  ( BuildModel (bmClockNs, bmDiagnostics, bmUnits)
  , ModuleInfo (miName, miStatus)
  , ModuleStatus (ModCompiling)
  , UnitInfo (uiModules)
  , countModulesByStatus
  )
import Buildr.Theme (SemanticRole (..), Theme, rasikaTheme)
import Buildr.View.Common
  ( formatDurationMs
  , paintBoldWithCaps
  , paintRoleWithCaps
  , renderColoredBarWithCaps
  )
import Data.List (sortOn)
import Data.Map.Strict qualified as Map (elems, findWithDefault)
import Data.Text (Text)
import Data.Text qualified as T (pack)

-- | Renders the single-line Zen view with default theme (§12.2).
renderZenView :: BuildModel -> Text
renderZenView = renderZenViewThemed rasikaTheme

-- | Renders the single-line Zen view with explicit theme (§12.2).
renderZenViewThemed :: Theme -> BuildModel -> Text
renderZenViewThemed = renderZenViewWithCaps defaultCaps

-- | Renders the single-line Zen view with explicit theme and capabilities (§12.2).
renderZenViewWithCaps :: TerminalCaps -> Theme -> BuildModel -> Text
renderZenViewWithCaps caps theme model =
  let counts = countModulesByStatus model
      doneCount = Map.findWithDefault 0 "done" counts
      failedCount = Map.findWithDefault 0 "failed" counts
      totalMods = sum (Map.elems counts)
      ratio = if totalMods > 0 then fromIntegral doneCount / fromIntegral totalMods else 0.0
      barRole
        | failedCount > 0 = RoleStateFailed
        | doneCount == totalMods && totalMods > 0 = RoleStateDone
        | otherwise = RoleStateCompiling
      bar = renderColoredBarWithCaps caps theme barRole defaultBarWidth ratio
      failMarker = stateGlyphForSet (tcGlyphSet caps) VisFailed
      statusStr
        | failedCount > 0 =
            paintBoldWithCaps caps theme RoleStateFailed (failMarker <> " " <> T.pack (show failedCount) <> " failed")
        | doneCount == totalMods && totalMods > 0 =
            paintBoldWithCaps caps theme RoleStateDone "completed"
        | otherwise =
            paintBoldWithCaps caps theme RoleStateCompiling "compiling"
      logo = paintBoldWithCaps caps theme RoleChromeAccent "buildr"
      -- compact mode (pending B3): what is compiling now, and the counts that matter
      compiling =
        sortOn
          (\(t, _) -> negate t)
          [(t, mi) | u <- Map.elems (bmUnits model), mi <- Map.elems (uiModules u), ModCompiling t <- [miStatus mi]]
      nowPart = case compiling of
        [] -> ""
        ((t, mi) : more) ->
          " · "
            <> paintRoleWithCaps
              caps
              theme
              RoleStateCompiling
              ( stateGlyphForSet (tcGlyphSet caps) VisCompiling
                  <> " "
                  <> unModuleName (miName mi)
                  <> " "
                  <> formatDurationMs (max 0 ((bmClockNs model - t) `div` 1000000))
              )
            <> (if null more then "" else paintRoleWithCaps caps theme RoleChromeMuted (" +" <> T.pack (show (length more))))
      nWarn = length [() | d <- bmDiagnostics model, diagSeverity d == SeverityWarning]
      nErr = length [() | d <- bmDiagnostics model, diagSeverity d == SeverityError]
      diagPart =
        (if nErr > 0 then " · " <> paintBoldWithCaps caps theme RoleStateFailed (T.pack (show nErr) <> (if nErr == 1 then " error" else " errors")) else "")
          <> (if nWarn > 0 then " · " <> paintRoleWithCaps caps theme RoleStateOverrun (T.pack (show nWarn) <> (if nWarn == 1 then " warning" else " warnings")) else "")
   in logo <> " " <> bar <> " " <> T.pack (show doneCount) <> "/" <> T.pack (show totalMods) <> " · " <> statusStr <> nowPart <> diagPart
