-- |
-- Module      : Audit.Acceptance
-- Description : Acceptance tests for Phase 2 (IMP-T01, IMP-T02).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Acceptance
  ( runAcceptanceTests
  ) where

import Buildr.Analytics
  ( BuildCountsReport (..)
  , BuildReport (..)
  , CriticalPathReport (..)
  , SlowestModuleReport (..)
  , buildReport
  , defaultAnalyticsOptions
  )
import Buildr.Caps (defaultCaps)
import Buildr.Event
  ( BuildCounts (..)
  , BuildOutcome (..)
  , DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , Event (..)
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
  , encodeEventLine
  , mkEvent
  , svrAcceptedEvents
  , validateEventLines
  )
import Buildr.Model (foldEvents, initialModel)
import Buildr.Text (renderBuildReportText)
import Buildr.View.Render (ViewFrame (..), renderUnifiedFrame)
import Buildr.View.State (ViewState (..), initialViewState, syncRowOrder)
import Control.Exception (evaluate)
import Data.List (isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import GHC.Clock (getMonotonicTimeNSec)

runAcceptanceTests :: IO Bool
runAcceptanceTests = do
  let u1 = UnitId "alpha-0.1-inplace"
      u2 = UnitId "beta-0.1-inplace"
      sampleEvents =
        [ mkEvent 1 100_000_000 SrcPlan ValueReported (PayloadPlanReady [PlanUnit u1 "alpha" "0.1" "lib" StyleLocal [] Nothing, PlanUnit u2 "beta" "0.1" "lib" StyleLocal [u1] Nothing])
        , mkEvent 2 110_000_000 SrcGraph ValueReported (PayloadGraphKnown u1 [ModuleNode "A" "src/A.hs" False, ModuleNode "B" "src/B.hs" False] [GraphEdge (Just "B") "A" False])
        , mkEvent 3 120_000_000 SrcGhc ValueObserved (PayloadModuleStarted u1 "A" 1 2 "src/A.hs" "A.o" Nothing)
        , mkEvent 4 170_000_000 SrcGhc ValueReported (PayloadModulePhase u1 "A" "Parser" 0 1024 (Just 250))
        , mkEvent 5 220_000_000 SrcGhc ValueReported (PayloadModuleFinished u1 "A")
        , mkEvent 6 230_000_000 SrcGhc ValueObserved (PayloadModuleStarted u1 "B" 2 2 "src/B.hs" "B.o" Nothing)
        , mkEvent 7 260_000_000 SrcGhc ValueReported (PayloadDiagnostic (Just u1) (DiagnosticPayload SeverityError (Just 6617) (SourceSpan "src/B.hs" 10 5 10 9) ["type mismatch"] [] Nothing))
        , mkEvent 8 280_000_000 SrcCabal ValueObserved (PayloadUnitFailed u1 1 Nothing)
        , mkEvent 9 300_000_000 SrcBuildr ValueDerived (PayloadBuildDone BuildFailed (BuildCounts 1 1 0 0 0) 200_000_000)
        ]

      -- 1. Cross-output agreement: screen frame & plain text read the same BuildReport
      m = foldEvents initialModel sampleEvents
      rep = buildReport defaultAnalyticsOptions m
      txt = renderBuildReportText defaultCaps rep
      frame = renderUnifiedFrame rep (syncRowOrder rep (initialViewState 120 30))
      headerTxt = T.unlines (vfHeader frame)
      c = brCounts rep
      countsAgree =
        bcCompiled c == 1
          && bcFailed c == 1
          && ("1 compiled" `T.isInfixOf` headerTxt)
          && ("1 compiled" `T.isInfixOf` txt)
          && ("1 failed" `T.isInfixOf` headerTxt)
          && ("1 failed" `T.isInfixOf` txt)
          && ("GHC-06617" `T.isInfixOf` txt)
          && case brSlowestModule rep of
            Just sm -> smModule sm == ModuleName "A" && ("A" `T.isInfixOf` headerTxt) && ("A" `T.isInfixOf` txt)
            Nothing -> False
          && case brCriticalPath rep of
            CprEmpty -> False
            _ -> True

      -- 2. Replay determinism with out-of-order timestamps (D3)
      reordered =
        [ if eventSeq e == 4 then e{eventTimestamp = 150_000_000} else e
        | e <- sampleEvents
        ]
      vr = validateEventLines (map encodeEventLine reordered)
      mReplay = foldEvents initialModel (svrAcceptedEvents vr)
      replayOk =
        length (svrAcceptedEvents vr) == length sampleEvents
          && brCounts (buildReport defaultAnalyticsOptions mReplay) == brCounts rep

      -- 3. Zero row churn (U1): appending new units/modules preserves every existing row prefix
      stepModels = drop 1 (scanl (\acc e -> foldEvents acc [e]) initialModel sampleEvents)
      stepStates = drop 1 (scanl (\vs mod' -> syncRowOrder (buildReport defaultAnalyticsOptions mod') vs) (initialViewState 120 30) stepModels)
      unitOrders = map vsUnitOrder stepStates
      unitStable = all (uncurry isPrefixOf) (zip unitOrders (drop 1 unitOrders))
      modStable =
        all
          ( \(a, b) ->
              all
                ( \(uid, msA) -> case Map.lookup uid (vsModuleOrder b) of
                    Just msB -> msA `isPrefixOf` msB
                    Nothing -> False
                )
                (Map.toList (vsModuleOrder a))
          )
          (zip stepStates (drop 1 stepStates))
      noChurnOk = unitStable && modStable

      -- 4. Pure unified frame contains no raw ANSI escape sequences
      noAnsiOk = not ("\ESC[" `T.isInfixOf` headerTxt) && not ("\ESC[" `T.isInfixOf` T.unlines (vfInspector frame))

  -- 5. Update + render latency sanity check on a 500-module synthetic build
  let uBig = UnitId "big-0.1-inplace"
      bigNodes = [ModuleNode (ModuleName ("M" <> T.pack (show i))) ("src/M" <> show i <> ".hs") False | i <- [1 :: Int .. 500]]
      bigEvents =
        mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady [PlanUnit uBig "big" "0.1" "lib" StyleLocal [] Nothing])
          : mkEvent 2 1000 SrcGraph ValueReported (PayloadGraphKnown uBig bigNodes [])
          : [ mkEvent (fromIntegral (i + 2)) (fromIntegral (i * 1000)) SrcGhc ValueObserved (PayloadModuleFinished uBig (ModuleName ("M" <> T.pack (show i))))
            | i <- [1 :: Int .. 500]
            ]
      mBig = foldEvents initialModel bigEvents
  t0 <- getMonotonicTimeNSec
  let rBig = buildReport defaultAnalyticsOptions mBig
      fBig = renderUnifiedFrame rBig (syncRowOrder rBig (initialViewState 120 40))
  _ <- evaluate (T.length (T.unlines (vfHeader fBig)) + length (vfTree fBig))
  t1 <- getMonotonicTimeNSec
  let elapsedMs = fromIntegral (t1 - t0) / (1_000_000 :: Double) :: Double
      perfOk = elapsedMs < 500.0 && bcCompiled (brCounts rBig) == 500

  let checks =
        [ ("IMP-T01 cross-output counts/slowest/GHC-06617 agreement", countsAgree)
        , ("IMP-T01/D3 replay determinism with out-of-order timestamps", replayOk)
        , ("IMP-T01/U1 zero row churn across live event stream", noChurnOk)
        , ("IMP-T01 unified frame emits zero raw ANSI escapes", noAnsiOk)
        , ("IMP-T01 500-module report+frame under 500ms budget", perfOk)
        ]
      failed = [nm | (nm, ok) <- checks, not ok]
  if null failed
    then pure True
    else do
      mapM_ (\nm -> putStrLn ("  FAIL [Acceptance]: " <> nm)) failed
      pure False
