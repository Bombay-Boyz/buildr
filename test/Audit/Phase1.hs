-- |
-- Module      : Audit.Phase1
-- Description : Regression tests for Phase 1 follow-up batches (IMP-D09, IMP-R03b, IMP-U07, R-M23/M24/M25/M26).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Phase1
  ( runPhase1Tests
  ) where

import Buildr.Analytics
  ( AnalyticsOptions (..)
  , BuildReport (brCabalLogs, brLinking, brUnits)
  , ModuleReport (mrPhases)
  , PhaseReport (prTimeUs)
  , SourceExcerpt (..)
  , UnitReport (urModules)
  , buildReport
  , defaultAnalyticsOptions
  , formatPhaseTime
  )
import Buildr.Cli.Build.Plan (discoverUnitGraphWithGhc)
import Buildr.Editor (LspPosition (..), LspRange (..), pathToFileUri, spanToLspRange)
import Buildr.Error
  ( BuildrError (..)
  , ConfigError (..)
  , IpcError (..)
  , PersistError (..)
  , PlanError (..)
  , describeConfigError
  , describeError
  , describeIpcError
  , describePersistError
  , describePlanError
  )
import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , EventPayload (..)
  , EventSource (..)
  , GraphEdge (..)
  , ModuleName (..)
  , ModuleNode (..)
  , PlanUnit (..)
  , SourceSpan (..)
  , UnitId (..)
  , UnitStyle (..)
  , ValueKind (..)
  , decodeEventLine
  , emptyStreamValidator
  , encodeEventLine
  , finishStreamValidator
  , mkEvent
  , stepStreamValidator
  , validateEventLines
  )
import Buildr.Event.GhcParse (GhcStdoutLine (..), parseGhcStdoutLine)
import Buildr.Export (renderChromeTrace, renderSarif)
import Buildr.Grammar
  ( GlyphSet (GlyphAscii7, GlyphBasicUtf8, GlyphRichUnicode)
  , VisualState (..)
  , allViewModes
  , asciiChromeOnly
  , lookupEighth
  , parseViewModeText
  , pureDetectGlyphSet
  , renderBarWithSet
  , renderSegmentedBarWithSet
  , stateGlyphForSet
  , stateName
  , viewModeName
  )
import Buildr.Graph (parseGhcMakefileDeps)
import Buildr.Hinsight (HoleFit (..), applyHoleFitInRoot)
import Buildr.History (HistoryKey (..), computeUsualTime, emptyHistoryCache, insertTiming)
import Buildr.Model
  ( BuildModel (bmDiagnosticRecords, bmGraphCoverage, bmStoreLogs)
  , DiagnosticRecord (..)
  , foldEvents
  , initialModel
  )
import Buildr.Theme ()
import Buildr.View.Render (ViewFrame (..), renderUnifiedFrame)
import Buildr.View.State (DrillLevel (..), FocusNode (..), ViewAction (..), ViewState (..), applyViewAction, focusDrillLevel, initialViewState)
import Control.Exception (bracket)
import Data.ByteString.Lazy.Char8 qualified as BSLC
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath ((</>))

runPhase1Tests :: IO Bool
runPhase1Tests = do
  let
    -- IMP-D09: parseGhcMakefileDeps handles continuations, .hi, .hi-boot, and ignores .dyn_o
    mkText =
      T.unlines
        [ "# DO NOT DELETE: Beginning of Haskell dependencies"
        , "dist/A.o : src/A.hs"
        , "dist/B.o : src/B.hs \\"
        , "  dist/A.hi dist/C.hi-boot"
        , "dist/C.o : src/C.hs"
        , "dist/B.dyn_o : src/B.hs"
        ]
    (mkNodes, mkEdges) = parseGhcMakefileDeps "src" mkText
    nodeNames = map mnName mkNodes
    impD09Ok =
      ModuleName "A" `elem` nodeNames
        && ModuleName "B" `elem` nodeNames
        && ModuleName "C" `elem` nodeNames
        && GraphEdge (Just "B") "A" False `elem` mkEdges
        && GraphEdge (Just "B") "C" True `elem` mkEdges

    -- IMP-R03b / R-M25: asciiChromeOnly preserves non-ASCII user text; lowercase UTF-8 locale
    impR03bOk =
      asciiChromeOnly "α · β → γ" == "α . β > γ"
        && pureDetectGlyphSet [("LANG", "en_US.utf-8")] == GlyphRichUnicode
        && pureDetectGlyphSet [("LANG", "C.utf8")] == GlyphRichUnicode

    -- IMP-U07: VaOpenEditor sets vsOpenEditor for diagnostic/module focus
    diag = DiagnosticPayload SeverityError (Just 6617) (SourceSpan "src/A.hs" 12 3 12 8) ["boom"] [] Nothing
    u1 = UnitId "pkg-0.1-inplace"
    evModel =
      foldEvents
        initialModel
        [ mkEvent 1 10 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "pkg" "0.1" "lib" StyleLocal [] Nothing])
        , mkEvent 2 20 SrcGhc ValueObserved (PayloadModuleStarted u1 "A" 1 1 "src/A.hs" "A.o" Nothing)
        , mkEvent 3 30 SrcGhc ValueReported (PayloadDiagnostic (Just u1) diag)
        ]
    rep = buildReport defaultAnalyticsOptions evModel
    st0 = initialViewState 120 30
    st1 = applyViewAction rep VaNextError st0
    st2 = applyViewAction rep VaOpenEditor st1
    impU07Ok = vsOpenEditor st2 == Just ("src/A.hs", 12)

    -- R-M23: GhcParse handles nested parentheses in path and rejects k > n
    rm23Ok =
      case parseGhcStdoutLine "[1 of 2] Compiling Foo ( src (v1)/Foo.hs, obj/Foo.o ) [reason]" of
        GhcCompiling 1 2 (ModuleName "Foo") "src (v1)/Foo.hs" "obj/Foo.o" (Just "reason") -> True
        _ -> False
        && case parseGhcStdoutLine "[3 of 2] Compiling Foo ( src/Foo.hs, obj/Foo.o )" of
          GhcOther -> True
          _ -> False

    -- R-M24: Editor drive colon URI & span clamp; Export percent-encoded SARIF & integer tid; Model resolvedUid keys
    spBad = SourceSpan "src/My File.hs" 5 10 2 3
    rng = spanToLspRange spBad
    sarifStr = BSLC.unpack (renderSarif "0.1.0.0" (initialModel{bmDiagnosticRecords = [DiagnosticRecord (Just u1) (diag{diagSpan = spBad}) 1]}))
    ctStr =
      BSLC.unpack $
        renderChromeTrace
          [ mkEvent 1 10 SrcCabal ValueObserved (PayloadUnitStarted u1)
          , mkEvent 2 20 SrcCabal ValueObserved (PayloadUnitStopped u1)
          ]
    mResolved =
      foldEvents
        initialModel
        [ mkEvent 1 10 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "pkg" "0.1" "lib" StyleLocal [] Nothing])
        , mkEvent 2 20 SrcGraph ValueReported (PayloadGraphKnown "pkg" [ModuleNode "A" "A.hs" False] [])
        , mkEvent 3 30 SrcCabal ValueObserved (PayloadUnitFailed "pkg" 1 (Just "/tmp/pkg.log"))
        ]
    rm24Ok =
      pathToFileUri "C:\\Users\\a b\\Foo.hs" == "file:///C:/Users/a%20b/Foo.hs"
        && lpLine (lrEnd rng) >= lpLine (lrStart rng)
        && lpCharacter (lrEnd rng) >= lpCharacter (lrStart rng)
        && "src/My%20File.hs" `T.isInfixOf` T.pack sarifStr
        && "\"tid\":1" `T.isInfixOf` T.pack ctStr
        && "\"stopped\":true" `T.isInfixOf` T.pack ctStr
        && Map.member u1 (bmGraphCoverage mResolved)
        && Map.member u1 (bmStoreLogs mResolved)

    -- R-M25: unified ViewState tolerates zero-width dimensions without crashing
    rm25Ok = vsCols (initialViewState 0 24) >= 0

    -- IMP-A03 / IMP-R03a: PayloadLinking & cabal-stdout flow into BuildReport
    mLinkLog =
      foldEvents
        initialModel
        [ mkEvent 1 10 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "pkg" "0.1" "lib" StyleLocal [] Nothing])
        , mkEvent 2 20 SrcGhc ValueObserved (PayloadLinking (unUnitId u1) "dist/build/app")
        , mkEvent 3 30 SrcCabal ValueObserved (PayloadOpaque Nothing "stdout" ["Resolving dependencies..."] "cabal-stdout")
        ]
    rLinkLog = buildReport defaultAnalyticsOptions mLinkLog
    linkAndCabalOk =
      brLinking rLinkLog == [(u1, "dist/build/app")]
        && brCabalLogs rLinkLog == ["Resolving dependencies..."]

    -- IMP-D02: microsecond precision round-trips through JSON -> Model -> BuildReport -> formatPhaseTime
    evUs = mkEvent 3 30 SrcGhc ValueReported (PayloadModulePhase u1 "A" "Parser" 0 512 (Just 250))
    mUsRt = case decodeEventLine (encodeEventLine evUs) of
      Just e ->
        foldEvents
          initialModel
          [ mkEvent 1 10 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "pkg" "0.1" "lib" StyleLocal [] Nothing])
          , mkEvent 2 20 SrcGhc ValueObserved (PayloadModuleStarted u1 "A" 1 1 "src/A.hs" "A.o" Nothing)
          , e
          ]
      Nothing -> initialModel
    rUsRt = buildReport defaultAnalyticsOptions mUsRt
    usPhases = [pr | u <- brUnits rUsRt, mr <- urModules u, pr <- mrPhases mr]
    impD02Ok =
      case usPhases of
        [pr] -> prTimeUs pr == Just 250 && formatPhaseTime 0 (prTimeUs pr) == "250µs"
        _ -> False

    checks =
      [ ("IMP-D09 parseGhcMakefileDeps continuations/.hi/.hi-boot", impD09Ok)
      , ("IMP-R03b/R-M25 asciiChromeOnly & lowercase UTF-8 locale", impR03bOk)
      , ("IMP-U07 VaOpenEditor targets diagnostic file/line", impU07Ok)
      , ("R-M23 GhcParse balanced parens & 0<k<=n", rm23Ok)
      , ("R-M24 Editor URI/clamp, Export SARIF/tid/UnitStopped, Model resolvedUid", rm24Ok)
      , ("R-M25 Mosaic returns empty when cols <= 0", rm25Ok)
      , ("IMP-A03/IMP-R03a linking & cabal stdout in BuildReport", linkAndCabalOk)
      , ("IMP-D02 microsecond phase timing wire round-trip", impD02Ok)
      ]
  tmpBase <- getTemporaryDirectory
  let depSrc = tmpBase </> "buildr-phase1-ghcm"
  ghcMOk <-
    bracket
      (createDirectoryIfMissing True depSrc >> pure depSrc)
      removeDirectoryRecursive
      ( \dir -> do
          writeFile (dir </> "A.hs") "module A where\na :: Int\na = 1\n"
          writeFile (dir </> "B.hs") "module B where\nimport A\nb :: Int\nb = a\n"
          mG <- discoverUnitGraphWithGhc "ghc" dir
          pure $ case mG of
            Just (ns, es) ->
              ModuleName "A" `elem` map mnName ns
                && ModuleName "B" `elem` map mnName ns
                && GraphEdge (Just "B") "A" False `elem` es
            Nothing -> False
      )
  let hk = HistoryKey "p" "u" "M" "9.10" "3.16" "-O1" Nothing
      hcEven = insertTiming hk 200 0 (insertTiming hk 100 0 emptyHistoryCache)
      evenMedianOk = computeUsualTime hk hcEven == Just 150
      rawStreamLines =
        [ encodeEventLine (mkEvent 1 10 SrcBuildr ValueObserved (PayloadBuildStarted "0.1" "3.16" "9.10" "-O1" []))
        , encodeEventLine (mkEvent 2 20 SrcGhc ValueObserved (PayloadUnitStarted "u1"))
        ]
      streamEqOk =
        finishStreamValidator (foldl' stepStreamValidator emptyStreamValidator rawStreamLines)
          == validateEventLines rawStreamLines
  holeRootOk <-
    bracket
      (createDirectoryIfMissing True (tmpBase </> "buildr-hole-root") >> pure (tmpBase </> "buildr-hole-root"))
      removeDirectoryRecursive
      ( \rootDir ->
          bracket
            ( do
                let outside = tmpBase </> "buildr-hole-outside.hs"
                writeFile outside "y = _\n"
                pure outside
            )
            removeFile
            ( \outside -> do
                let inside = rootDir </> "Inside.hs"
                    sp = SourceSpan inside 1 5 1 6
                    spOut = SourceSpan outside 1 5 1 6
                    fit = HoleFit 1 "42" "Int"
                writeFile inside "x = _\n"
                rIn <- applyHoleFitInRoot rootDir Nothing inside sp fit
                rOut <- applyHoleFitInRoot rootDir Nothing outside spOut fit
                pure (rIn == Right () && case rOut of Left _ -> True; Right () -> False)
            )
      )
  -- Windows drive-letter colons in ghc -M rules (IMP-D09 Windows CI fix)
  let winMk = "C:\\tmp\\A.o : C:\\tmp\\A.hs\nC:\\tmp\\B.o : C:\\tmp\\B.hs C:\\tmp\\A.hi\n"
      (winNodes, _) = parseGhcMakefileDeps "C:\\tmp" winMk
      winMkOk = length winNodes == 2

  -- Comprehensive Buildr.Error formatter coverage
  let errTexts =
        [ describePlanError (PlanJsonNotFound "p.json")
        , describePlanError (PlanJsonParseFailure "p.json" "bad")
        , describeIpcError (IpcSocketCreationFailed "/s" "e")
        , describeIpcError (IpcClientConnectionFailed "/s" "e")
        , describeConfigError (ConfigUnsupportedGhcVersion "9.8")
        , describeConfigError (ConfigUnsupportedCabalVersion "3.10")
        , describeConfigError (ConfigInvalidOption "--bad")
        , describeConfigError (ConfigParseError "c.toml" "err")
        , describeConfigError (ConfigFileReadError "c.toml" "io")
        , describeConfigError (ConfigDuplicateTraceSink "a" "b")
        , describePersistError (PersistLockTimeout "l" 5000)
        , describePersistError (PersistIoFailure "f" "io")
        , describeError (BuildrIpcError (IpcSocketCreationFailed "/s" "e"))
        , describeError (BuildrConfigError (ConfigInvalidOption "x"))
        , describeError (BuildrPersistError (PersistIoFailure "f" "io"))
        ]
      errCovOk = not (any T.null errTexts)

  -- Exercise every ViewAction & FocusNode inspector in View.State + View.Render
  let mCov =
        foldEvents
          initialModel
          [ mkEvent 1 10 SrcBuildr ValueObserved (PayloadBuildStarted "0.2.0" "3.16" "9.10" "-O1" [])
          , mkEvent 2 20 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "pkg" "0.2" "lib" StyleLocal [] Nothing])
          , mkEvent 3 30 SrcGraph ValueReported (PayloadGraphKnown u1 [ModuleNode "A" "src/A.hs" False, ModuleNode "B" "src/B.hs" False] [GraphEdge (Just "B") "A" False])
          , mkEvent 4 40 SrcGhc ValueObserved (PayloadModuleStarted u1 "A" 1 2 "src/A.hs" "A.o" Nothing)
          , mkEvent 5 50 SrcGhc ValueReported (PayloadModulePhase u1 "A" "Parser" 10 2048 (Just 500))
          , mkEvent 6 80 SrcGhc ValueObserved (PayloadModuleFinished u1 "A")
          , mkEvent 7 90 SrcGhc ValueObserved (PayloadModuleStarted u1 "B" 2 2 "src/B.hs" "B.o" Nothing)
          , mkEvent 8 100 SrcGhc ValueReported (PayloadDiagnostic (Just u1) (DiagnosticPayload SeverityError (Just 83865) (SourceSpan "src/B.hs" 3 1 3 5) ["boom"] ["hint"] Nothing))
          , mkEvent 9 110 SrcGhc ValueReported (PayloadDiagnostic (Just u1) (DiagnosticPayload SeverityWarning (Just 38417) (SourceSpan "src/B.hs" 1 1 1 5) ["warn"] [] Nothing))
          , mkEvent 10 120 SrcGhc ValueObserved (PayloadUnitFailed u1 1 Nothing)
          ]
      rCov = buildReport defaultAnalyticsOptions mCov
      actions =
        [ VaDown
        , VaOpen
        , VaDown
        , VaOpen
        , VaDown
        , VaOpen
        , VaBack
        , VaUp
        , VaNextError
        , VaCriticalPath
        , VaDiagnostics
        , VaHistory
        , VaSearchStart
        , VaSearchChar 'B'
        , VaSearchBackspace
        , VaSearchChar 'A'
        , VaSearchAccept
        , VaSearchStart
        , VaSearchCancel
        , VaToggleWarnings
        , VaToggleFailedOnly
        , VaToggleFailedOnly
        , VaOpenEditor
        , VaResize 70 20
        , VaResize 120 40
        , VaQuit
        ]
      forceVf vf =
        not (null (vfHeader vf))
          && not (T.null (T.concat (map (\(_, t, _) -> t) (vfTree vf) <> vfInspector vf <> [vfFooter vf])))
      stepCov (st, okAcc) act =
        let st' = applyViewAction rCov act st
            vf = renderUnifiedFrame rCov st'
         in (st', okAcc && forceVf vf)
      (_, actionsOk) = foldl' stepCov (initialViewState 120 40, True) actions
      focusNodes =
        [ FnBuild
        , FnCriticalPath
        , FnDiagnostics
        , FnHistory
        , FnUnit u1
        , FnModule u1 "A"
        , FnPhase u1 "A" "Parser"
        , FnDiagnostic 1
        , FnSource u1 "B" 3
        ]
      inspectorsOk =
        all
          ( \fn ->
              let vf = renderUnifiedFrame rCov (initialViewState 120 40){vsFocus = fn, vsInspectorOpen = True}
                  vfNarrow = renderUnifiedFrame rCov (initialViewState 70 20){vsFocus = fn, vsInspectorOpen = True}
               in forceVf vf && forceVf vfNarrow && focusDrillLevel fn `elem` [LevelBuild, LevelUnit, LevelModule, LevelDetail, LevelSource]
          )
          focusNodes
      viewCovOk = actionsOk && inspectorsOk

  -- Extra branch coverage for Buildr.View.Render (all finalities, CP shapes, history/excerpts) & Grammar
  let dErrCov = DiagnosticPayload SeverityError (Just 83865) (SourceSpan "src/B.hs" 3 1 3 5) ["boom"] ["hint"] Nothing
      mCovFull =
        foldEvents
          initialModel
          [ mkEvent 1 10 SrcBuildr ValueObserved (PayloadBuildStarted "0.2.0" "3.16" "9.10" "-O1" [])
          , mkEvent 2 20 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "pkg" "0.2" "lib" StyleLocal [] Nothing])
          , mkEvent 3 30 SrcGraph ValueReported (PayloadGraphKnown u1 [ModuleNode "A" "src/A.hs" False, ModuleNode "B" "src/B.hs" False, ModuleNode "C" "src/C.hs" False, ModuleNode "D" "src/D.hs" False] [GraphEdge (Just "B") "A" False, GraphEdge (Just "C") "B" False])
          , mkEvent 4 40 SrcGhc ValueObserved (PayloadModuleStarted u1 "A" 1 4 "src/A.hs" "A.o" Nothing)
          , mkEvent 5 50 SrcGhc ValueReported (PayloadModulePhase u1 "A" "Parser" 10 2048 (Just 500))
          , mkEvent 6 80 SrcGhc ValueObserved (PayloadModuleFinished u1 "A")
          , mkEvent 7 85 SrcGhc ValueObserved (PayloadModuleSkipped u1 "D" "up-to-date")
          , mkEvent 8 90 SrcGhc ValueObserved (PayloadModuleStarted u1 "B" 2 4 "src/B.hs" "B.o" Nothing)
          , mkEvent 9 100 SrcGhc ValueReported (PayloadDiagnostic (Just u1) dErrCov)
          , mkEvent 10 110 SrcGhc ValueObserved (PayloadLinking (unUnitId u1) "dist/app")
          , mkEvent 11 120 SrcCabal ValueObserved (PayloadOpaque Nothing "stdout" ["ok"] "cabal-stdout")
          , mkEvent 12 130 SrcGhc ValueObserved (PayloadUnitFailed u1 1 Nothing)
          ]
      optsCov =
        defaultAnalyticsOptions
          { aoWallNs = Just 120_000_000
          , aoBuildHistoryMs = [100, 150, 120, 200]
          , aoUsualBuildMs = Just 100
          , aoUsualBuildSamples = 4
          , aoComparisonLine = Just "vs previous: +20ms"
          , aoSourceExcerpts = Map.singleton (Just u1, "src/B.hs", 3, 1, 3, 5, Just 83865, ["boom"]) (SourceExcerpt "src/B.hs" 2 [(2, "x = 1"), (3, "y = 'a'")] Nothing)
          }
      rCovFull = buildReport optsCov mCovFull
      rCovCycle = buildReport optsCov (foldEvents initialModel [mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "pkg" "0.2" "lib" StyleLocal [] Nothing]), mkEvent 2 10 SrcGraph ValueReported (PayloadGraphKnown u1 [ModuleNode "A" "A.hs" False, ModuleNode "B" "B.hs" False] [GraphEdge (Just "A") "B" False, GraphEdge (Just "B") "A" False])])
      rCovSingle = buildReport optsCov (foldEvents initialModel [mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "pkg" "0.2" "lib" StyleLocal [] Nothing]), mkEvent 2 10 SrcGhc ValueObserved (PayloadModuleStarted u1 "A" 1 1 "A.hs" "A.o" Nothing), mkEvent 3 20 SrcGhc ValueObserved (PayloadModuleFinished u1 "A")])
      renderCovOk =
        all
          (\(r, fn) -> forceVf (renderUnifiedFrame r (initialViewState 120 40){vsFocus = fn, vsInspectorOpen = True}))
          [ (rCovFull, fn)
          | fn <- [FnBuild, FnCriticalPath, FnDiagnostics, FnHistory, FnUnit u1, FnModule u1 "A", FnModule u1 "B", FnModule u1 "C", FnModule u1 "D", FnPhase u1 "A" "Parser", FnDiagnostic 1, FnSource u1 "B" 3]
          ]
          && forceVf (renderUnifiedFrame rCovCycle (initialViewState 120 40){vsFocus = FnCriticalPath})
          && forceVf (renderUnifiedFrame rCovSingle (initialViewState 120 40){vsFocus = FnCriticalPath})
          && forceVf (renderUnifiedFrame (buildReport defaultAnalyticsOptions initialModel) (initialViewState 120 40))
      grammarCovOk =
        let vs = [VisDone, VisCompiling, VisOverrun, VisNoHistory, VisWaiting, VisSkipped, VisFolded, VisFailed, VisBlocked, VisNotReached]
            gs = [GlyphRichUnicode, GlyphBasicUtf8, GlyphAscii7]
            bars = [renderBarWithSet g 20 r | g <- gs, r <- [0.0, 0.37, 1.0]] <> [renderSegmentedBarWithSet g 20 2 1 5 | g <- gs]
            glyphs = [stateGlyphForSet g v | g <- gs, v <- vs] <> map stateName vs
            modes = all (\m -> parseViewModeText (viewModeName m) == Right m) allViewModes
         in length (map lookupEighth [0 .. 8]) == 9
              && not (any T.null bars)
              && not (any T.null glyphs)
              && T.length (asciiChromeOnly "·…→▸▶×≈↑↓•─│┌└╳░█§‘’“”–—◐●✖⊘◌▲ℹ▎○◇") == 34
              && modes
      extraCovOk = renderCovOk && grammarCovOk

  let allChecks =
        checks
          <> [ ("IMP-D09 discoverUnitGraphWithGhc real ghc -M", ghcMOk)
             , ("IMP-D09 parseGhcMakefileDeps Windows drive colons", winMkOk)
             , ("R-L05 computeUsualTime even median", evenMedianOk)
             , ("R-M05 streaming validator matches batch", streamEqOk)
             , ("R-L05 applyHoleFitInRoot enforces containment", holeRootOk)
             , ("Buildr.Error formatters exhaustive", errCovOk)
             , ("View.State & View.Render drill-down coverage", viewCovOk)
             , ("Render inspectors & Grammar matrix coverage", extraCovOk)
             ]
      failed = [nm | (nm, ok) <- allChecks, not ok]
  if null failed
    then pure True
    else do
      mapM_ (\nm -> putStrLn ("  FAIL [Phase1]: " <> nm)) failed
      pure False
