-- |
-- Module      : Buildr.Dashboard.Render
-- Description : Responsive Rev 1.2 Dashboard renderer assembling projection and layout layers.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Dashboard.Render
  ( renderDashboard
  ) where

import Buildr.Caps (TerminalCaps (..), TerminalDimensions (..))
import Buildr.Dashboard.Layout
  ( HierRow (hrPinned, hrText)
  , buildHierarchyRows
  , clipLine
  , fitBudget
  , fmtDurMs
  , formatColumns
  , paintBoldDash
  , paintRoleDash
  , sanPlain
  )
import Buildr.Dashboard.Projection
  ( CriticalPathInfo (..)
  , CriticalPathResult (..)
  , DashboardOptions (..)
  , DashboardProjection (..)
  , PhaseShare (..)
  , finalityLabel
  , projectDashboard
  , roundTo10ms
  )
import Buildr.Event (ModuleName (..))
import Buildr.Grammar (GlyphSet (..), VisualState (..), asciiFor, stateGlyphForSet)
import Buildr.Model (BuildFinality (..), BuildModel (..), BuildStartedMeta (..), countModulesByStatus)
import Buildr.Theme (SemanticRole (..), Theme (..))
import Buildr.View.Common (renderWeightedOverallBar)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T

-- | Pure responsive Dashboard renderer (zero IO, deterministic).
renderDashboard ::
  TerminalCaps ->
  Theme ->
  TerminalDimensions ->
  DashboardOptions ->
  BuildFinality ->
  BuildModel ->
  Text
renderDashboard caps theme dims opts finality model
  | cols < 60 || rows < 10 =
      let zen = renderCompactZen caps theme opts finality model
       in if cols > 0
            then T.unlines (map (clipLine gs cols) (T.lines zen))
            else asciiFor gs zen
  | otherwise =
      let proj = projectDashboard opts finality model
          budget = max 1 (rows - 1)
          hierW = max 10 (cols - 30)
          showVersion = hierW >= 24

          -- Tiered analytics lines by breakpoint
          analyticsCandidates
            | cols >= 100 && rows >= 20 = fullAnalytics proj opts
            | cols >= 80 && rows >= 18 = compactAnalytics proj
            | otherwise = []

          -- Section 1: identity / status (never dropped)
          headerLine = clipLine gs cols (renderIdentityLine caps theme proj model)
          -- Section 2: duration / warnings / history (suppressed only if extreme height squeeze)
          metaLine = clipLine gs cols (renderMetricsLine caps theme proj opts model)
          -- Section 3: tree header (never dropped)
          treeHeader = clipLine gs cols (renderTreeHeader caps theme hierW)
          -- Section 6: legend/footer (dropped after analytics when tight)
          footerLine = clipLine gs cols (renderFooterLine caps theme gs cols)

          -- Build hierarchy rows split into pinned vs droppable recent Done
          hierItems = buildHierarchyRows caps theme opts proj model hierW showVersion
          pinnedRows = [r | r <- hierItems, hrPinned r]
          otherRows = [r | r <- hierItems, not (hrPinned r)]

          fixedTop = [headerLine, metaLine, treeHeader]
          fixedTopLen = length fixedTop -- 3

          -- Try fitting full layout: fixedTop + hierarchy + analytics + footer <= budget
          availAfterTop = budget - fixedTopLen
          (chosenHier, chosenAnalytics, chosenFooter) =
            fitBudget hierItems pinnedRows otherRows analyticsCandidates footerLine availAfterTop
          allLines =
            fixedTop
              <> map (clipLine gs cols . hrText) chosenHier
              <> map (clipLine gs cols) chosenAnalytics
              <> map (clipLine gs cols) chosenFooter
       in T.unlines allLines
 where
  cols = tdCols dims
  rows = tdRows dims
  gs = tcGlyphSet caps

renderCompactZen :: TerminalCaps -> Theme -> DashboardOptions -> BuildFinality -> BuildModel -> Text
renderCompactZen caps theme opts finality model =
  let counts = countModulesByStatus model
      doneC = Map.findWithDefault 0 "done" counts
      failC = Map.findWithDefault 0 "failed" counts
      totC = sum (Map.elems counts)
      durTxt = case (doWallNs opts, doElapsedNs opts) of
        (Just w, _) -> " · " <> fmtDurMs (roundTo10ms w)
        (_, Just e) -> " · " <> fmtDurMs (roundTo10ms e)
        _ -> ""
      failTxt = if failC > 0 then " · " <> T.pack (show failC) <> " failed" else ""
   in paintBoldDash caps theme RoleChromeAccent "buildr"
        <> " "
        <> finalityLabel finality
        <> " "
        <> T.pack (show doneC)
        <> "/"
        <> T.pack (show totC)
        <> failTxt
        <> durTxt

renderIdentityLine :: TerminalCaps -> Theme -> DashboardProjection -> BuildModel -> Text
renderIdentityLine caps theme proj model =
  let status = finalityLabel (dpFinality proj)
      role = case dpFinality proj of
        FinalSuccess -> RoleStateDone
        FinalFailure -> RoleStateFailed
        FinalCancelled -> RoleStateBlocked
        FinalInterrupted -> RoleStateOverrun
        FinalBuildrError -> RoleStateFailed
        FinalRunning -> RoleStateCompiling
      meta = case bmStartedMeta model of
        Just sm -> " · GHC " <> bsmGhcVersion sm <> " · " <> bsmProfile sm
        Nothing -> ""
      modLabel
        | dpGraphComplete proj = T.pack (show (dpKnownModules proj)) <> " modules"
        | dpKnownModules proj > 0 = T.pack (show (dpKnownModules proj)) <> " known modules (partial)"
        | otherwise = "modules pending"
   in paintBoldDash caps theme RoleChromeAccent "buildr"
        <> " · "
        <> paintBoldDash caps theme role status
        <> " · "
        <> modLabel
        <> meta

renderMetricsLine :: TerminalCaps -> Theme -> DashboardProjection -> DashboardOptions -> BuildModel -> Text
renderMetricsLine caps theme proj opts model =
  let durPart = case (dpDurationLabel proj, dpDurationMs proj, dpDurationKind proj) of
        (Just lbl, Just ms, Just kind) ->
          [lbl <> ": " <> fmtDurMs ms <> " (" <> kind <> ")"]
        _ -> []
      overrunPart = case dpOverrunText proj of
        Just txt -> [paintRoleDash caps theme RoleStateOverrun txt]
        Nothing -> []
      errPart = [T.pack (show (dpErrors proj)) <> " errors" | dpErrors proj > 0]
      warnPart = [T.pack (show (dpWarnings proj)) <> " warnings" | dpWarnings proj > 0]
      progressPart =
        [ renderWeightedOverallBar caps theme 10 (\uid mn -> Map.lookup (uid, mn) (doHistoryLoaded opts)) model
        | dpKnownModules proj > 0 && not (Map.null (doHistoryLoaded opts))
        ]
      etaPart = case dpOverallEtaMs proj of
        Just eta -> ["~" <> fmtDurMs eta <> " est. remaining (" <> T.pack (show (doUsualSamples opts)) <> " samples)"]
        Nothing
          | dpRemainingTimed proj + dpRemainingUntimed proj > 0 ->
              [T.pack (show (dpRemainingTimed proj)) <> " timed · " <> T.pack (show (dpRemainingUntimed proj)) <> " untimed"]
          | otherwise -> []
      parts = progressPart <> durPart <> overrunPart <> errPart <> warnPart <> etaPart
   in if null parts then "awaiting observed timings" else T.intercalate " · " parts

renderTreeHeader :: TerminalCaps -> Theme -> Int -> Text
renderTreeHeader caps theme hierW =
  paintBoldDash caps theme RoleChromeTextStrong (formatColumns hierW "Package / Component / Module" "Stage" "Time")

renderFooterLine :: TerminalCaps -> Theme -> GlyphSet -> Int -> Text
renderFooterLine caps theme gs cols =
  let g = stateGlyphForSet gs
      wide =
        g VisDone
          <> " done  "
          <> g VisCompiling
          <> " compiling  "
          <> g VisFailed
          <> " failed  "
          <> g VisBlocked
          <> " blocked  "
          <> g VisSkipped
          <> " skipped  "
          <> g VisWaiting
          <> " waiting  "
          <> g VisNotReached
          <> " not reached"
      compact =
        g VisDone
          <> " done "
          <> g VisCompiling
          <> " compile "
          <> g VisFailed
          <> " fail "
          <> g VisBlocked
          <> " block "
          <> g VisSkipped
          <> " skip "
          <> g VisWaiting
          <> " wait "
          <> g VisNotReached
          <> " unreached"
      txt = if T.length (asciiFor gs wide) <= cols then wide else compact
   in paintRoleDash caps theme RoleChromeMutedStrong txt

compactAnalytics :: DashboardProjection -> [Text]
compactAnalytics proj =
  catMaybes [renderPhaseLine proj, renderCriticalPathLine proj]

fullAnalytics :: DashboardProjection -> DashboardOptions -> [Text]
fullAnalytics proj opts =
  catMaybes
    [ renderTopTimingsLine proj
    , renderPhaseLine proj
    , renderCriticalPathLine proj
    , Just ("slots: " <> T.pack (show (dpBusySlots proj)) <> "/" <> T.pack (show (dpTotalSlots proj)) <> " (observed)")
    , doComparisonLine opts
    ]

renderTopTimingsLine :: DashboardProjection -> Maybe Text
renderTopTimingsLine proj = case dpTopTimings proj of
  [] -> Nothing
  xs ->
    let items = [sanPlain (unModuleName mn) <> " " <> fmtDurMs ms | ((_, mn), ms) <- xs]
        more = ["+" <> T.pack (show (dpOmittedTimings proj)) <> " others" | dpOmittedTimings proj > 0]
     in Just ("top timings: " <> T.intercalate " · " (items <> more))

renderPhaseLine :: DashboardProjection -> Maybe Text
renderPhaseLine proj = case dpPhases proj of
  [] -> Nothing
  xs ->
    let parts = [psLabel p <> " " <> T.pack (show (psPercent p)) <> "%" | p <- xs]
     in Just ("reported compiler phase work: " <> T.intercalate " · " parts)

renderCriticalPathLine :: DashboardProjection -> Maybe Text
renderCriticalPathLine proj = case dpCriticalPath proj of
  CpEmpty -> Nothing
  CpCyclic -> Just "dependency graph cyclic; critical path unavailable"
  CpNoEdges (Just ((_, mn), ms)) ->
    Just ("longest measured module: " <> sanPlain (unModuleName mn) <> " " <> fmtDurMs ms)
  CpNoEdges Nothing ->
    Just "longest measured module: unavailable"
  CpPath (CriticalPathInfo dur _ partial incomplete estN) ->
    let prefix = if estN > 0 then "~" else ""
        quals =
          catMaybes
            [ if partial then Just "partial graph" else Nothing
            , if incomplete then Just "incomplete timings" else Nothing
            , if estN > 0 then Just (T.pack (show estN) <> " est. nodes") else Nothing
            ]
        qualTxt = if null quals then "" else " (" <> T.intercalate ", " quals <> ")"
        label = if partial then "known dependency path >= " else "dependency path "
     in Just (label <> prefix <> fmtDurMs dur <> qualTxt)
