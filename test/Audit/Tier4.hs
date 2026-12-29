-- |
-- Module      : Audit.Tier4
-- Description : Regression tests for Tier 4 (R-C04/C05, R-H06/H07/H13/H17/H18/H19/H20/H21, D11, D13).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Tier4
  ( runTier4Tests
  ) where

import Buildr.Caps
  ( TerminalCaps (..)
  , defaultCaps
  , formatDiagnosticWithCaps
  , formatOsc8Link
  , pureDetectColorDepth
  )
import Buildr.Cli.Args
  ( CliBuildOpts (..)
  , CliInvocation (..)
  , Command (..)
  , extractCompilerOverride
  , partitionCliArgs
  )
import Buildr.Dashboard.Layout (HierRow (..), fitBudget, paintBoldDash)
import Buildr.Event
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , ErrorStyle (..)
  , EventPayload (..)
  , EventSource (..)
  , SourceSpan (..)
  , ValueKind (..)
  , mkEvent
  , stepDumpJoin
  )
import Buildr.Export (renderChromeTrace, renderStepSummary)
import Buildr.Model (DiagnosticRecord (..), initialModel, BuildModel (bmDiagnosticRecords))
import Buildr.Render.Diagnostic (formatDiagnostic)
import Buildr.Terminal.Sanitize (SanitizePolicy (..), isSgrSequence, sanitize, unSafeText)
import Buildr.Theme (ColorDepth (..), SemanticRole (..), rasikaTheme)
import Buildr.View.Common (paintBoldWithCaps)
import Buildr.Width (truncateToCols, visibleWidth)
import Data.ByteString.Lazy.Char8 qualified as BSLC
import Data.Text qualified as T

runTier4Tests :: IO Bool
runTier4Tests = do
  let -- R-C04: Trojan-Source bidi & Cf format characters blocked
      bidiIn = "a\x202E" <> "b\x2066" <> "c\x200F" <> "d\x061C" <> "e\x200B" <> "f\xFEFF"
      bidiOut = unSafeText (sanitize StripAll bidiIn)
      rc04Ok =
        not (any (`T.elem` bidiOut) ['\x202E', '\x2066', '\x200F', '\x061C', '\x200B', '\xFEFF'])
          && T.length bidiOut == 12 -- 6 letters + 6 U+FFFD replacements

      -- R-H18: Dangerous SGR params rejected while safe visual codes allowed
      rh18Ok =
        isSgrSequence "[31m"
          && isSgrSequence "[38;2;10;20;30m"
          && isSgrSequence "[4:3m"
          && isSgrSequence "[0m"
          && not (isSgrSequence "[5m")
          && not (isSgrSequence "[8m")
          && not (isSgrSequence "[9m")

      -- R-C05: OSC 8 strips C1 U+009C (ST), U+009B, and bidi controls
      oscOut = formatOsc8Link "file:///a\x009C\x009B\x202Eb.hs" "lbl\x009Cx"
      rc05Ok =
        not ("\x009C" `T.isInfixOf` oscOut)
          && not ("\x009B" `T.isInfixOf` oscOut)
          && not ("\x202E" `T.isInfixOf` oscOut)

      -- R-H19: FORCE_COLOR=0/1/2/3 & NO_COLOR & monochrome paintBold
      monoCaps = defaultCaps{tcColorDepth = DepthMonochrome}
      rh19Ok =
        pureDetectColorDepth [("FORCE_COLOR", "0"), ("TERM", "xterm-256color")] == DepthMonochrome
          && pureDetectColorDepth [("FORCE_COLOR", "1"), ("TERM", "dumb")] == DepthAnsi16
          && pureDetectColorDepth [("FORCE_COLOR", "3"), ("TERM_PROGRAM", "Apple_Terminal")] == DepthTrueColor24
          && pureDetectColorDepth [("NO_COLOR", "1"), ("FORCE_COLOR", "3")] == DepthMonochrome
          && paintBoldWithCaps monoCaps rasikaTheme RoleStateDone "hi" == "hi"
          && paintBoldDash monoCaps rasikaTheme RoleStateDone "hi" == "hi"

      -- R-H20: Width skips DCS/APC/C1 CSI and does not coalesce ZWJ after ASCII
      rh20Ok =
        visibleWidth "\ESC[31mab\ESC[0m" == 2
          && visibleWidth ("\x009B" <> "31mab" <> "\x009B" <> "0m") == 2
          && visibleWidth "\ESCPqhello\ESC\\ab" == 2
          && visibleWidth "a\x200D\&b" == 2
          && truncateToCols 0 "hello" == ""

      -- D13 / R-H06: -j 8 goes to cboCabalArgs, not cboTargets
      d13Ok = case partitionCliArgs False ["build", "-j", "8"] of
        InvokeCommand (CmdBuild opts) -> null (cboTargets opts) && cboCabalArgs opts == ["-j", "8"]
        _ -> False

      -- R-H07: --ghc-options -w is not stolen as compiler override
      rh07Ok =
        extractCompilerOverride ["--ghc-options", "-w", "--enable-tests"]
          == (Nothing, ["--ghc-options", "-w", "--enable-tests"])
          && extractCompilerOverride ["-w/opt/ghc/bin/ghc"]
            == (Just "/opt/ghc/bin/ghc", [])

      -- R-H13: Chrome Trace emits B before E; Step summary escapes HTML/Markdown
      ctBytes =
        renderChromeTrace
          [ mkEvent 1 100 SrcCabal ValueObserved (PayloadUnitStarted "u1")
          , mkEvent 2 200 SrcCabal ValueObserved (PayloadUnitCompleted "u1" 0)
          ]
      ctStr = BSLC.unpack ctBytes
      bIdx = T.length (fst (T.breakOn "\"ph\":\"B\"" (T.pack ctStr)))
      eIdx = T.length (fst (T.breakOn "\"ph\":\"E\"" (T.pack ctStr)))
      evilDiag = DiagnosticPayload SeverityError (Just 6617) (SourceSpan "a`b.hs" 1 1 1 2) ["<script>x</script>|pipe"] [] Nothing
      ssTxt = renderStepSummary (initialModel{bmDiagnosticRecords = [DiagnosticRecord (Just "u1") evilDiag 1]}) 1_000_000
      rh13Ok =
        bIdx < eIdx
          && not ("<script>" `T.isInfixOf` ssTxt)
          && "&lt;script&gt;" `T.isInfixOf` ssTxt
          && "``a`b.hs:1``" `T.isInfixOf` ssTxt

      -- R-H17: stepDumpJoin flushes after <= 16 unmatched lines
      (_, flushed) =
        foldl'
          (\(p, out) ln -> let (p', m) = stepDumpJoin p ln in (p', maybe out (const True) m))
          (Nothing, False)
          ("*** Simplifier (" : replicate 18 "  continuation line")
      rh17Ok = flushed

      -- D11: formatDiagnostic and formatDiagnosticWithCaps zero-pad GHC-06617
      d11Ok =
        "GHC-06617" `T.isInfixOf` formatDiagnostic evilDiag
          && "GHC-06617" `T.isInfixOf` formatDiagnosticWithCaps defaultCaps ErrorClassic evilDiag

      -- R-H21: fitBudget Case 5 never exceeds availAfterTop
      pinned5 = [HierRow True ("p" <> T.pack (show i)) | i <- [1 :: Int .. 5]]
      (kept5, an5, foot5) = fitBudget pinned5 pinned5 [] [] "footer" 3
      rh21Ok = length kept5 + length an5 + length foot5 <= 3

      checks =
        [ ("R-C04 bidi & Cf Trojan-Source chars blocked", rc04Ok)
        , ("R-H18 safe SGR allow-list rejects blink/conceal/strike", rh18Ok)
        , ("R-C05 OSC 8 strips U+009C/U+009B/bidi", rc05Ok)
        , ("R-H19 FORCE_COLOR=0/1/3, NO_COLOR & monochrome paintBold", rh19Ok)
        , ("R-H20 Width skips DCS/C1 CSI & guards ZWJ after ASCII", rh20Ok)
        , ("D13/R-H06 buildr build -j 8 keeps 8 in cabalArgs", d13Ok)
        , ("R-H07 extractCompilerOverride skips --ghc-options -w", rh07Ok)
        , ("R-H13 Chrome Trace order B<E + Step Summary escaping", rh13Ok)
        , ("R-H17 stepDumpJoin flushes bounded unmatched brackets", rh17Ok)
        , ("D11 zero-padded GHC-06617 in Diagnostic & Caps", d11Ok)
        , ("R-H21 fitBudget Case 5 fits within availAfterTop", rh21Ok)
        ]
      failed = [nm | (nm, ok) <- checks, not ok]
  if null failed
    then pure True
    else do
      mapM_ (\nm -> putStrLn ("  FAIL [Tier4]: " <> nm)) failed
      pure False
