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

import Buildr.Analytics (BuildReport (brCabalLogs, brLinking, brUnits), ModuleReport (mrPhases), PhaseReport (prTimeUs), UnitReport (urModules), buildReport, defaultAnalyticsOptions, formatPhaseTime)
import Buildr.Caps (TerminalDimensions (tdCols), defaultCaps, defaultDimensions)
import Buildr.Cli.Build.Plan (discoverUnitGraphWithGhc)
import Buildr.Editor (LspPosition (..), LspRange (..), pathToFileUri, spanToLspRange)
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
import Buildr.Grammar (GlyphSet (GlyphRichUnicode), asciiChromeOnly, pureDetectGlyphSet)
import Buildr.Graph (parseGhcMakefileDeps)
import Buildr.Hinsight (HoleFit (..), applyHoleFitInRoot)
import Buildr.History (HistoryKey (..), computeUsualTime, emptyHistoryCache, insertTiming)
import Buildr.Model
  ( BuildModel (bmDiagnosticRecords, bmGraphCoverage, bmStoreLogs)
  , DiagnosticRecord (..)
  , foldEvents
  , initialModel
  )
import Buildr.Theme (rasikaTheme)
import Buildr.View.Mosaic (renderMosaicViewWithDimsAndCaps)
import Buildr.View.State (ViewAction (..), ViewState (..), applyViewAction, initialViewState)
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

    -- R-M25: Mosaic returns empty string when cols <= 0
    rm25Ok = renderMosaicViewWithDimsAndCaps defaultCaps rasikaTheme (defaultDimensions{tdCols = 0}) evModel == ""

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
  let allChecks =
        checks
          <> [ ("IMP-D09 discoverUnitGraphWithGhc real ghc -M", ghcMOk)
             , ("R-L05 computeUsualTime even median", evenMedianOk)
             , ("R-M05 streaming validator matches batch", streamEqOk)
             , ("R-L05 applyHoleFitInRoot enforces containment", holeRootOk)
             ]
      failed = [nm | (nm, ok) <- allChecks, not ok]
  if null failed
    then pure True
    else do
      mapM_ (\nm -> putStrLn ("  FAIL [Phase1]: " <> nm)) failed
      pure False
