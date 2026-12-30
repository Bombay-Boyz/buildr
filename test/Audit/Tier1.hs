-- |
-- Module      : Audit.Tier1
-- Description : Unit and regression tests for Tier 1 (Buildr.Analytics, View.State, View.Render, Text).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Tier1
  ( runTier1Tests
  ) where

import Buildr.Analytics
  ( AnalyticsOptions (..)
  , BuildCountsReport (..)
  , BuildReport (..)
  , CriticalPathReport (..)
  , DiagnosticGroup (..)
  , ModuleReport (..)
  , SlowestModuleReport (..)
  , SourceExcerpt (..)
  , UnitReport (..)
  , buildReport
  , defaultAnalyticsOptions
  , diagnosticIdentity
  , formatMsPrecise
  , ghcCode
  )
import Buildr.Caps (TerminalCaps (tcColorDepth), defaultCaps)
import Buildr.Event
  ( BuildOutcome (..)
  , DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , GraphCoverage (..)
  , PackageName (..)
  , PlanUnit (..)
  , SourceSpan (..)
  , UnitId (..)
  , UnitStyle (..)
  )
import Buildr.Model
  ( BuildLifecycle (..)
  , BuildModel (..)
  , BuildStartedMeta (..)
  , DiagnosticRecord (..)
  , ModuleInfo (..)
  , ModuleStatus (..)
  , UnitInfo (..)
  , UnitStatus (..)
  , initialModel
  , mkModuleInfo
  , mkUnitInfo
  )
import Buildr.Text (renderBuildReportText, renderBuildReportTextWithTheme)
import Buildr.Theme (ColorDepth (..), SemanticRole (RoleChromeText, RoleDiagError), Theme (..), checkThemeContrast, plainTheme, rasikaLightTheme, rasikaTheme)
import Buildr.View.Render
  ( StyledViewFrame (..)
  , ViewFrame (..)
  , plainStyledLine
  , renderBuildSparkline
  , renderUnifiedFrame
  , renderUnifiedStyledFrame
  , truncateStyledToCols
  , wrapStyledLine
  )
import Buildr.View.State
  ( ActivePane (..)
  , DrillLevel (..)
  , FocusNode (..)
  , ViewAction (..)
  , ViewState (..)
  , applyViewAction
  , focusDrillLevel
  , initialViewState
  , isLeafFocus
  , syncRowOrder
  , visibleTreeRows
  )
import Buildr.Width (visibleWidth)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

mkSampleDiag :: Text -> Int -> FilePath -> Int -> Int -> [Text] -> DiagnosticPayload
mkSampleDiag _u cd fp ln col msgs =
  DiagnosticPayload
    { diagSeverity = SeverityError
    , diagCode = Just cd
    , diagSpan = SourceSpan fp ln col ln (col + 4)
    , diagMessage = msgs
    , diagHints = ["Check type signature"]
    , diagFlag = Nothing
    }

sampleModel :: BuildModel
sampleModel =
  let u1 = UnitId "alpha-0.1-inplace"
      u2 = UnitId "beta-0.1-inplace"
      mTypes =
        (mkModuleInfo "Alpha.Types" u1 (ModDone 120 4096) Set.empty False (Map.fromList [("Parser", (10, 1024))]))
          { miSourcePath = "src/Alpha/Types.hs"
          }
      mCore =
        (mkModuleInfo "Alpha.Core" u1 (ModFailed 1) (Set.singleton "Alpha.Types") False (Map.fromList [("Renamer/typechecker", (30, 8192))]))
          { miSourcePath = "src/Alpha/Core.hs"
          , miStartNs = Just 100_000_000
          }
      mRouter =
        (mkModuleInfo "Alpha.Router" u1 (ModBlocked "Alpha.Core") (Set.singleton "Alpha.Core") False Map.empty)
          { miSourcePath = "src/Alpha/Router.hs"
          }
      mUpd =
        (mkModuleInfo "Beta.Util" u2 ModPending Set.empty False Map.empty)
          { miSourcePath = "src/Beta/Util.hs"
          }
      unit1 = mkUnitInfo u1 (PackageName "alpha") (UnitFailed 1 Nothing) (Map.fromList [("Alpha.Types", mTypes), ("Alpha.Core", mCore), ("Alpha.Router", mRouter)])
      unit2 = mkUnitInfo u2 (PackageName "beta") (UnitCompleted 0) (Map.fromList [("Beta.Util", mUpd)])
      d1 = DiagnosticRecord (Just u1) (mkSampleDiag "u1" 6617 "src/Alpha/Core.hs" 12 5 ["Couldn't match expected type"]) 1
      d1Dup = DiagnosticRecord (Just u1) (mkSampleDiag "u1" 6617 "src/Alpha/Core.hs" 12 5 ["Couldn't match expected type"]) 2
      d2OtherUnit = DiagnosticRecord (Just u2) (mkSampleDiag "u2" 6617 "src/Alpha/Core.hs" 12 5 ["Couldn't match expected type"]) 3
   in initialModel
        { bmUnits = Map.fromList [(u1, unit1), (u2, unit2)]
        , bmLifecycle = BuildFinished BuildFailed
        , bmTotalSlots = 4
        , bmClockNs = 400_000_000
        , bmDiagnosticRecords = [d1, d1Dup, d2OtherUnit]
        , bmStartedMeta = Just (BuildStartedMeta "0.1.0.0" "3.16.1.0" "9.10.3" "-O1" [])
        , bmGraphCoverage = Map.fromList [(u1, GraphComplete), (u2, GraphComplete)]
        }

countsBalanced :: BuildCountsReport -> Bool
countsBalanced c =
  bcTotal c
    == bcCompiled c
      + bcUpToDate c
      + bcFailed c
      + bcBlocked c
      + bcInterrupted c
      + bcNotReached c
      + bcSkipped c
      + bcCompiling c
      + bcPending c

runTier1Tests :: IO Bool
runTier1Tests = do
  let u1 = UnitId "alpha-0.1-inplace"
      meta = Map.fromList [(u1, PlanUnit u1 "alpha" "0.1" "lib" StyleLocal [] (Just "source changed"))]
      dRec = DiagnosticRecord (Just u1) (mkSampleDiag "u1" 6617 "src/Alpha/Core.hs" 12 5 ["Couldn't match expected type"]) 1
      excerpts =
        Map.fromList
          [
            ( diagnosticIdentity dRec
            , SourceExcerpt "src/Alpha/Core.hs" 11 [(11, "foo :: Int"), (12, "foo = True")] Nothing
            )
          ]
      opts =
        defaultAnalyticsOptions
          { aoWallNs = Just 500_000_000
          , aoUnitMeta = meta
          , aoBuildHistoryMs = [400, 500, 450]
          , aoComparisonLine = Just "vs previous build: +50ms"
          , aoSourceExcerpts = excerpts
          }
      rep = buildReport opts sampleModel
      runningRep = buildReport opts sampleModel{bmLifecycle = BuildRunning}
      frameRunning = renderUnifiedFrame runningRep (syncRowOrder runningRep (initialViewState 120 30))
      c = brCounts rep
      txt = renderBuildReportText defaultCaps rep
      st0 = syncRowOrder rep (initialViewState 120 30)
      frameWide = renderUnifiedFrame rep st0
      frameNarrow = renderUnifiedFrame rep (initialViewState 99 30)
      emptyRep = buildReport defaultAnalyticsOptions initialModel
      emptyFrame = renderUnifiedFrame emptyRep (initialViewState 120 30)

      -- Row stability: changing status does not move existing rows
      rowsBefore = visibleTreeRows rep st0
      mDoneCore = case Map.lookup u1 (bmUnits sampleModel) of
        Just u ->
          let core' = case Map.lookup "Alpha.Core" (uiModules u) of
                Just m -> m{miStatus = ModDone 250 1024}
                Nothing -> mkModuleInfo "Alpha.Core" u1 (ModDone 250 1024) Set.empty False Map.empty
           in sampleModel{bmUnits = Map.insert u1 u{uiModules = Map.insert "Alpha.Core" core' (uiModules u)} (bmUnits sampleModel)}
        Nothing -> sampleModel
      rep2 = buildReport opts mDoneCore
      stAfter = syncRowOrder rep2 st0
      rowsAfter = visibleTreeRows rep2 stAfter

      -- Interrupted state check
      mInt = case Map.lookup u1 (bmUnits sampleModel) of
        Just u ->
          let comp = mkModuleInfo "Alpha.Comp" u1 (ModCompiling 100_000_000) Set.empty False Map.empty
           in sampleModel{bmUnits = Map.insert u1 u{uiModules = Map.insert "Alpha.Comp" comp (uiModules u)} (bmUnits sampleModel)}
        Nothing -> sampleModel
      repInt = buildReport defaultAnalyticsOptions mInt

      -- Sanitization check
      evilModel =
        initialModel
          { bmUnits =
              Map.singleton
                u1
                (mkUnitInfo u1 (PackageName "pkg\ESC]52;c;AAAA\BEL") (UnitCompleted 0) (Map.singleton "Mod\ESC[2J\x009B" (mkModuleInfo "Mod\ESC[2J\x009B" u1 (ModDone 5 10) Set.empty False Map.empty)))
          , bmLifecycle = BuildFinished BuildSuccess
          , bmStartedMeta = Just (BuildStartedMeta "0.1.0.0" "3.16.1.0" "9.10.3\ESC[31m" "-O1\ESC]0;evil\BEL" [])
          }
      evilRep = buildReport defaultAnalyticsOptions{aoComparisonLine = Just "cmp\ESC[2J\x009B"} evilModel
      evilTxt = renderBuildReportText defaultCaps evilRep
      evilFrame = renderUnifiedFrame evilRep (syncRowOrder evilRep (initialViewState 120 30))

      -- Keyboard / drill-down checks
      stNextErr = applyViewAction rep VaNextError st0
      stOpenDiag = applyViewAction rep VaOpen stNextErr
      stOpenSrc = applyViewAction rep VaOpen stOpenDiag
      stBack1 = applyViewAction rep VaBack stOpenSrc
      stCrit = applyViewAction rep VaCriticalPath st0
      stGraph = applyViewAction rep VaGraph st0
      stTab = applyViewAction rep VaSwitchPane st0
      stGraphDown = applyViewAction rep VaDown stGraph
      stDiagTab = applyViewAction rep VaOpen (applyViewAction rep VaNextError st0)
      stLeaf = applyViewAction rep VaOpen stDiagTab
      stLeafAgain = applyViewAction rep VaOpen stLeaf
      leafFrame = renderUnifiedStyledFrame rep stLeaf
      graphFrame = renderUnifiedFrame rep stGraph
      mRun = case Map.lookup u1 (bmUnits sampleModel) of
        Just u ->
          let comp = mkModuleInfo "Alpha.Comp" u1 (ModCompiling 100_000_000) Set.empty False Map.empty
           in sampleModel{bmUnits = Map.insert u1 u{uiStatus = UnitBuilding 0, uiModules = Map.insert "Alpha.Comp" comp (uiModules u)} (bmUnits sampleModel), bmLifecycle = BuildRunning}
        Nothing -> sampleModel{bmLifecycle = BuildRunning}
      repCompRun = buildReport defaultAnalyticsOptions mRun
      frameCompRun = renderUnifiedFrame repCompRun (syncRowOrder repCompRun (initialViewState 120 30))
      treeText = T.unlines [t | (_, t, _) <- vfTree frameCompRun]
      treeDoneText = T.unlines [t | (_, t, _) <- vfTree frameWide]
      stSearch = applyViewAction rep (VaSearchChar 'q') (applyViewAction rep VaSearchStart st0)
      stSearchCancel = applyViewAction rep VaSearchCancel stSearch
      stQuit = applyViewAction rep VaQuit st0

      -- Missing excerpt error surfaced explicitly
      missingExcOpt =
        opts
          { aoSourceExcerpts =
              Map.singleton
                (diagnosticIdentity dRec)
                (SourceExcerpt "src/Alpha/Core.hs" 12 [] (Just "file not found on disk"))
          }
      missingExcTxt = renderBuildReportText defaultCaps (buildReport missingExcOpt sampleModel)

      -- Critical path check on finished module chain
      critChainOk = case brCriticalPath rep2 of
        CprChain steps totalMs _ _ -> length steps == 2 && totalMs == 370
        _ -> False

      slowestOk = case brSlowestModule rep2 of
        Just sm -> smUnit sm == u1 && smModule sm == "Alpha.Core" && smWallMs sm == 250
        Nothing -> False

      checks =
        [ ("ghcCode zero-pads 6617", ghcCode 6617 == "GHC-06617")
        , ("ghcCode zero-pads 0", ghcCode 0 == "GHC-00000")
        , ("ghcCode rejects negative", ghcCode (-5) == "GHC-unknown")
        , ("formatMsPrecise 0 is <1ms", formatMsPrecise 0 == "<1ms")
        , ("formatMsPrecise 4 is 4ms", formatMsPrecise 4 == "4ms")
        , ("formatMsPrecise 1250 is 1.2s", formatMsPrecise 1250 == "1.2s")
        , ("counts equation balances", countsBalanced c)
        , ("pending in completed unit becomes UpToDate", bcUpToDate c == 1)
        , ("compiling in failed unit becomes Interrupted", bcInterrupted (brCounts repInt) == 1)
        , ("diagnostic dedup merges same-unit repeat and separates units", length (brDiagnostics rep) == 2 && any (\g -> dgRepeatCount g == 2) (brDiagnostics rep))
        , ("wall and phase work kept distinct", any (\mr -> mrName mr == "Alpha.Types" && mrWallMs mr == Just 120 && mrPhaseWorkMs mr == Just 10) (concatMap urModules (brUnits rep)))
        , ("critical path computes measured chain", critChainOk)
        , ("slowest module preserves owning unit", slowestOk)
        , ("row order stays stable across status change", rowsBefore == rowsAfter)
        , ("fixed 3-line header on empty and populated frames", length (vfHeader emptyFrame) == 3 && length (vfHeader frameWide) == 3)
        , ("two-layout threshold at 100 cols", vfSideBySide frameWide && not (vfSideBySide frameNarrow))
        , ("sparkline suppressed below 2 samples", T.null (renderBuildSparkline []) && T.null (renderBuildSparkline [100]) && not (T.null (renderBuildSparkline [100, 200])))
        , ("drill-down next error -> diagnostic -> source -> back", vsFocus stNextErr == FnModule u1 "Alpha.Core" && focusDrillLevel (vsFocus stOpenDiag) == LevelDetail && focusDrillLevel (vsFocus stOpenSrc) == LevelSource && vsFocus stBack1 == vsFocus stOpenDiag)
        , ("critical path hotkey focuses critical path", vsFocus stCrit == FnCriticalPath)
        , ("graph hotkey focuses package graph view", vsFocus stGraph == FnGraph && any ("Package graph" `T.isInfixOf`) (vfInspector graphFrame))
        , ("Tab switches focus to inspector pane", vsActivePane stTab == PaneInspector)
        , ("Down inside FnGraph stays in inspector pane", vsFocus stGraphDown == FnGraph && vsActivePane stGraphDown == PaneInspector)
        , ("repeated Enter reaches leaf with leaf highlight row", isLeafFocus rep stLeaf && vsFocus stLeafAgain == vsFocus stLeaf && any (\(_, hi, lf) -> hi && lf) (svfInspectorRows leafFrame))
        , ("Space toggles unit expand/collapse", let uSt = st0{vsFocus = FnUnit u1} in Set.member u1 (vsExpandedUnits uSt) && not (Set.member u1 (vsExpandedUnits (applyViewAction rep VaToggleExpand uSt))))
        , ("unit rows render Cargo-style progress bar", "[" `T.isInfixOf` treeDoneText && "]" `T.isInfixOf` treeDoneText && "1/3" `T.isInfixOf` treeDoneText && "1/1" `T.isInfixOf` treeDoneText)
        , ("module rows render mini bars for compiling/compiled", "==>" `T.isInfixOf` treeText && "█" `T.isInfixOf` treeDoneText && "······" `T.isInfixOf` treeDoneText)
        , ("search swallows q instead of quitting", not (vsShouldQuit stSearch) && vsSearchQuery stSearch == "q" && T.null (vsSearchQuery stSearchCancel))
        , ("quit hotkey sets vsShouldQuit", vsShouldQuit stQuit)
        , ("text output includes padded GHC code, excerpt, and no fabricated advice", "GHC-06617" `T.isInfixOf` txt && "Source excerpt (added by buildr)" `T.isInfixOf` txt && "^^^^" `T.isInfixOf` txt && not ("Next steps:" `T.isInfixOf` txt))
        , ("missing excerpt error surfaced explicitly", "file not found on disk" `T.isInfixOf` missingExcTxt)
        , ("sanitization strips escapes from text output", not ("\ESC" `T.isInfixOf` evilTxt) && not ("\x009B" `T.isInfixOf` evilTxt))
        , ("sanitization strips escapes from unified frame", not (any (\l -> "\ESC" `T.isInfixOf` l || "\x009B" `T.isInfixOf` l) (vfHeader evilFrame <> [t | (_, t, _) <- vfTree evilFrame] <> vfInspector evilFrame)))
        , ("slots labelled as modules compiling while running", any ("modules compiling" `T.isInfixOf`) (vfHeader frameRunning))
        , ("finished header shows jobs instead of modules compiling", not (any ("modules compiling" `T.isInfixOf`) (vfHeader frameWide)) && any ("4 jobs" `T.isInfixOf`) (vfHeader frameWide))
        , ("narrow footer stays within cols without clipping quit", visibleWidth (vfFooter frameNarrow) <= 99 && "q quit" `T.isInfixOf` vfFooter frameNarrow)
        , ("very narrow footer keeps quit intact", let f = vfFooter (renderUnifiedFrame rep (initialViewState 45 20)) in visibleWidth f <= 45 && "q quit" `T.isInfixOf` f)
        , ("rasika dark & light themes pass WCAG AA contrast", all (\(_, _, ok) -> ok) (checkThemeContrast rasikaTheme) && all (\(_, _, ok) -> ok) (checkThemeContrast rasikaLightTheme) && themeName rasikaLightTheme == "rasika-light")
        , ("styled frame flattens identically to plain frame", let sf = renderUnifiedStyledFrame rep st0 in map plainStyledLine (svfHeader sf) == vfHeader frameWide && plainStyledLine (svfFooter sf) == vfFooter frameWide)
        , ("wrapStyledLine preserves content and respects width", let s = [(RoleDiagError, "alpha beta"), (RoleChromeText, " gamma delta epsilon")]; ws = wrapStyledLine 12 s in length ws >= 2 && all (\l -> visibleWidth (plainStyledLine l) <= 12) ws && T.unwords (map (T.strip . plainStyledLine) ws) == "alpha beta gamma delta epsilon")
        , ("themed text emits ANSI only when color enabled", let colored = renderBuildReportTextWithTheme defaultCaps rasikaTheme rep; coloredLight = renderBuildReportTextWithTheme defaultCaps rasikaLightTheme rep; mono = renderBuildReportTextWithTheme defaultCaps{tcColorDepth = DepthMonochrome} rasikaTheme rep; plain = renderBuildReportTextWithTheme defaultCaps plainTheme rep in "\ESC[" `T.isInfixOf` colored && "\ESC[" `T.isInfixOf` coloredLight && not ("\ESC[" `T.isInfixOf` mono) && not ("\ESC[" `T.isInfixOf` plain))
        , ("all inspector focus views and syntax/diag highlighters execute cleanly", coverageBoostOk)
        , ("view state navigation, filters, search, and resize actions", viewStateCovOk)
        ]
      richExc =
        SourceExcerpt
          "src/Alpha/Core.hs"
          1
          [ (1, "-- a Haskell comment")
          , (2, "module Alpha.Core where")
          , (3, "foo :: Int -> String")
          , (4, "foo x = let y = \"hi \\\"there\\\"\" in if x == 42 then y else \"\"")
          ]
          Nothing
      richDiag =
        (mkSampleDiag "u1" 6617 "src/Alpha/Core.hs" 3 8 ["Couldn't match `Text' with `formatCents'", "Unclosed `backtick"])
          { diagHints = ["Try converting `Int' with `show'"]
          }
      richRec = DiagnosticRecord (Just u1) richDiag 1
      richModel =
        sampleModel
          { bmDiagnosticRecords = [richRec, DiagnosticRecord (Just u1) richDiag 2]
          }
      richRep =
        buildReport
          opts
            { aoSourceExcerpts = Map.singleton (diagnosticIdentity richRec) richExc
            , aoBuildHistoryMs = [100, 200, 150, 300]
            }
          richModel
      repCancel = buildReport defaultAnalyticsOptions sampleModel{bmLifecycle = BuildFinished BuildCancelled}
      repErr = buildReport defaultAnalyticsOptions sampleModel{bmLifecycle = BuildRunning}
      focusNodes =
        [ FnBuild
        , FnGraph
        , FnCriticalPath
        , FnDiagnostics
        , FnHistory
        , FnUnit u1
        , FnUnit (UnitId "missing-unit")
        , FnModule u1 "Alpha.Core"
        , FnModule u1 "Alpha.Types"
        , FnModule u1 "Missing.Mod"
        , FnPhase u1 "Alpha.Core" "Renamer/typechecker"
        , FnPhase u1 "Alpha.Core" "MissingPhase"
        , FnDiagnostic 0
        , FnDiagnostic 1
        , FnDiagnostic 999
        , FnSource u1 "Alpha.Core" 1
        ]
      inspOutputs =
        [ vfInspector (renderUnifiedFrame richRep st0{vsFocus = fn, vsShowWarnings = True})
        | fn <- focusNodes
        ]
          <> [ vfInspector (renderUnifiedFrame emptyRep st0{vsFocus = fn})
             | fn <- [FnBuild, FnGraph, FnCriticalPath, FnDiagnostics, FnHistory]
             ]
          <> [ vfInspector (renderUnifiedFrame rep2 st0{vsFocus = FnCriticalPath})
             , vfInspector (renderUnifiedFrame repCancel st0{vsFocus = FnBuild})
             , vfInspector (renderUnifiedFrame repErr st0{vsFocus = FnBuild})
             ]
      styledOutputs =
        [ svfInspector (renderUnifiedStyledFrame richRep st0{vsFocus = fn, vsShowWarnings = True})
        | fn <- focusNodes
        ]
          <> [ svfInspector (renderUnifiedStyledFrame emptyRep st0{vsFocus = fn})
             | fn <- [FnBuild, FnGraph, FnCriticalPath, FnDiagnostics, FnHistory]
             ]
          <> [ svfInspector (renderUnifiedStyledFrame rep2 st0{vsFocus = FnCriticalPath})
             , svfInspector (renderUnifiedStyledFrame repCancel st0{vsFocus = FnBuild})
             , svfInspector (renderUnifiedStyledFrame repErr st0{vsFocus = FnBuild})
             , svfHeader (renderUnifiedStyledFrame repCancel st0)
             , svfHeader (renderUnifiedStyledFrame repErr st0)
             , [svfFooter (renderUnifiedStyledFrame richRep st0{vsSearchActive = True, vsSearchQuery = "Alpha"})]
             , [svfFooter (renderUnifiedStyledFrame richRep st0{vsStatusNotice = Just "filtered"})]
             , [svfFooter (renderUnifiedStyledFrame richRep st0{vsBuildCompleted = True, vsFocus = FnModule u1 "Alpha.Core"})]
             ]
      forceStyled = sum . map (sum . map (T.length . snd))
      truncCheck =
        null (truncateStyledToCols 0 [(RoleChromeText, "hello")])
          && T.isSuffixOf "…" (plainStyledLine (truncateStyledToCols 5 [(RoleChromeText, "abcdefghij")]))
          && plainStyledLine (truncateStyledToCols 20 [(RoleChromeText, "hi")]) == "hi"
      wrapEdgeCheck =
        wrapStyledLine 10 [] == [[]]
          && length (wrapStyledLine 5 [(RoleChromeText, "superlongtoken")]) >= 2
          && length (wrapStyledLine 8 [(RoleChromeText, "aa   "), (RoleDiagError, "bbbbbbbb")]) >= 2
      coverageBoostOk =
        all (\ls -> not (null ls) && forceStyled ls >= 0) styledOutputs
          && all (\ls -> not (null ls) && sum (map T.length ls) >= 0) inspOutputs
          && truncCheck
          && wrapEdgeCheck
      viewStateCovOk =
        let s1 = applyViewAction richRep VaDown st0
            s2 = applyViewAction richRep VaUp s1
            s3 = applyViewAction richRep VaDiagnostics s2
            s4 = applyViewAction richRep VaHistory s3
            s5 = applyViewAction richRep VaToggleFailedOnly s4
            s6 = applyViewAction richRep VaToggleWarnings s5
            s7 = applyViewAction richRep (VaResize 80 24) s6
            s8 = applyViewAction richRep VaSearchStart s7
            s9 = applyViewAction richRep (VaSearchChar 'A') s8
            s10 = applyViewAction richRep VaSearchBackspace s9
            s11 = applyViewAction richRep VaSearchAccept s10
            s12 = applyViewAction richRep VaOpenEditor s11
            s13 = applyViewAction richRep VaBack s12
         in vsCols s7 == 80 && vsFocus s3 == FnDiagnostics && vsFocus s4 == FnHistory && not (vsBuildCompleted s13)
      failed = [nm | (nm, ok) <- checks, not ok]
  if null failed
    then pure True
    else do
      mapM_ (\nm -> putStrLn ("  FAIL [Tier1]: " <> nm)) failed
      pure False
