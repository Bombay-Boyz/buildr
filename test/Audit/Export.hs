-- |
-- Module      : Audit.Export
-- Description : Unit tests for SARIF 2.1.0, Chrome Trace, GitHub step summary, and shell completions (audit M-16).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Export
  ( exportTestTree
  ) where

import Buildr.Core
import Buildr.Export
  ( Shell (..)
  , allShells
  , parseShell
  , renderChromeTrace
  , renderSarif
  , renderShellCompletion
  , renderStepSummary
  )
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as BSL
import Data.Foldable (toList)
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)

exportTestTree :: TestTree
exportTestTree =
  testGroup
    "export"
    [ testCase "SARIF 2.1.0 encodes errors, warnings, and locationless diagnostics" testSarif
    , testCase "Chrome Trace JSON encodes units, phases, modules, and diagnostics" testChromeTrace
    , testCase "GitHub step summary renders Markdown table and error list" testStepSummary
    , testCase "Shell completion parsing and generation cover bash/zsh/fish" testCompletions
    ]

sampleEvents :: [Event]
sampleEvents =
  [ mkEvent 1 0 SrcPlan ValueReported (PayloadPlanReady [PlanUnit "u1" "pkg" "0.1" "lib" StyleLocal [] Nothing])
  , mkEvent 2 1000 SrcGhc ValueObserved (PayloadUnitStarted "u1")
  , mkEvent 3 2000 SrcGhc ValueObserved (PayloadModuleStarted "u1" "A" 1 1 "src/A.hs" "A.o" Nothing)
  , mkEvent 4 5000000 SrcGhc ValueReported (PayloadModulePhase "u1" "A" "Parser" 2 1024 (Just 2100))
  , mkEvent
      5
      6000000
      SrcGhc
      ValueReported
      (PayloadDiagnostic (Just "u1") (DiagnosticPayload SeverityError (Just 83865) (SourceSpan "src/A.hs" 3 7 3 13) ["Type mismatch"] [] Nothing))
  , mkEvent
      6
      7000000
      SrcGhc
      ValueReported
      (PayloadDiagnostic (Just "u1") (DiagnosticPayload SeverityWarning Nothing (SourceSpan "" 0 0 0 0) ["No location warning"] [] Nothing))
  , mkEvent 7 8000000 SrcGhc ValueReported (PayloadModuleFinished "u1" "A")
  , mkEvent 8 9000000 SrcGhc ValueObserved (PayloadUnitFailed "u1" 1 Nothing)
  , mkEvent 9 10000000 SrcBuildr ValueDerived (PayloadBuildDone BuildFailed (BuildCounts 0 1 0 0 0) 10000000)
  ]

testSarif :: IO ()
testSarif = do
  let m = foldEvents initialModel sampleEvents
      bs = renderSarif "0.1.0.0" m
      ok = case Aeson.decode bs :: Maybe Aeson.Value of
        Just (Aeson.Object top) ->
          KM.lookup "version" top == Just (Aeson.String "2.1.0")
            && case KM.lookup "runs" top of
              Just (Aeson.Array runs) -> case toList runs of
                (Aeson.Object r : _) -> case KM.lookup "results" r of
                  Just (Aeson.Array res) ->
                    length (toList res) == 2
                      && BSL.toStrict bs /= ""
                  _ -> False
                _ -> False
              _ -> False
        _ -> False
  assertBool ("invalid SARIF output: " <> show bs) ok

testChromeTrace :: IO ()
testChromeTrace = do
  let bs = renderChromeTrace sampleEvents
      ok = case Aeson.decode bs :: Maybe Aeson.Value of
        Just (Aeson.Object top) ->
          case KM.lookup "traceEvents" top of
            Just (Aeson.Array evs) -> length (toList evs) >= 5
            _ -> False
        _ -> False
  assertBool ("invalid Chrome Trace JSON: " <> show bs) ok

testStepSummary :: IO ()
testStepSummary = do
  let m = foldEvents initialModel sampleEvents
      md = renderStepSummary m 1_500_000_000
      ok =
        "## buildr Summary — FAILED" `T.isInfixOf` md
          && "| Wall time | 1.5 s |" `T.isInfixOf` md
          && "src/A.hs:3" `T.isInfixOf` md
          && "GHC-83865" `T.isInfixOf` md
  assertBool ("unexpected step summary:\n" <> T.unpack md) ok

testCompletions :: IO ()
testCompletions = do
  let hasSarif sh = case sh of
        ShellFish -> "-l sarif" `T.isInfixOf` renderShellCompletion sh
        _ -> "--sarif" `T.isInfixOf` renderShellCompletion sh
      ok =
        parseShell "bash" == Right ShellBash
          && parseShell "ZSH" == Right ShellZsh
          && parseShell "fish" == Right ShellFish
          && (case parseShell "pwsh" of Left _ -> True; Right _ -> False)
          && all (\sh -> not (T.null (renderShellCompletion sh)) && hasSarif sh) allShells
  assertBool "shell completion checks failed" ok
