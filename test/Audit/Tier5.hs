{-# LANGUAGE CPP #-}

-- |
-- Module      : Audit.Tier5
-- Description : Regression tests for Tier 5 (R-M02, R-M03, R-M04, R-M20, R-M21, R-M22, R-H08 Graph).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Tier5
  ( runTier5Tests
  ) where

import Buildr.Cli.Args
  ( CliBuildOpts (cboThemeName)
  , CliInvocation (..)
  , Command (CmdBuild, CmdReplay, CmdTimeline)
  , ReplayOpts (roTheme)
  , TimelineOpts (toTheme)
  , formatCliHelp
  , partitionCliArgs
  , validateTraceTargets
  )
import Buildr.Cli.Build (resolvePlanPath)
import Buildr.Config (BuildConfig (..), parseTomlConfig)
import Buildr.Event (SourceSpan (..))
import Buildr.Graph (discoverSourceFilesReport, parseImports, stripHaskellComments)
import Buildr.Hinsight (DiagnosticExplanation (..), formatExplanation)
import Buildr.Plan (RebuildCause (..), classifyRebuildCause, loadPlanJson, parseHiDiffs)
import Control.Exception (bracket)
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.Text qualified as T
import System.Directory
  ( createDirectoryIfMissing
  , getTemporaryDirectory
  , removeDirectoryRecursive
  )
import System.FilePath ((</>))
#if !defined(mingw32_HOST_OS)
import System.Posix.Files (createSymbolicLink)
#endif

createSelfLink :: FilePath -> IO ()
#if !defined(mingw32_HOST_OS)
createSelfLink dir = createSymbolicLink dir (dir </> "loop")
#else
createSelfLink _ = pure ()
#endif

runTier5Tests :: IO Bool
runTier5Tests = do
  let
    -- R-M02: resolvePlanPath honors --builddir and --project-dir
    rm02Ok =
      resolvePlanPath [] == "dist-newstyle" </> "cache" </> "plan.json"
        && resolvePlanPath ["--builddir", "dist-alt"] == "dist-alt" </> "cache" </> "plan.json"
        && resolvePlanPath ["--builddir=dist-eq"] == "dist-eq" </> "cache" </> "plan.json"
        && resolvePlanPath ["--project-dir", "sub", "--builddir", "dist-x"]
          == "sub" </> "dist-x" </> "cache" </> "plan.json"
        && resolvePlanPath ["--project-dir=sub2"] == "sub2" </> "dist-newstyle" </> "cache" </> "plan.json"

    -- R-M03: -V, subcommand --help/-h, value-flag skipping in findQueryArg, updated help topics
    rm03Ok =
      partitionCliArgs False ["-V"] == InvokeVersion
        && partitionCliArgs False ["build", "--help"] == InvokeHelp (Just "build")
        && partitionCliArgs False ["watch", "--help"] == InvokeHelp (Just "watch")
        && partitionCliArgs False ["theme", "-h"] == InvokeHelp (Just "theme")
        && partitionCliArgs False ["doctor", "--help"] == InvokeHelp (Just "doctor")
        && case partitionCliArgs False ["build", "--builddir", "--dry-run"] of
          InvokeCabalQuery _ _ -> False
          _ -> True
        && "timeline" `isInfixOf` formatCliHelp False Nothing
        && "completions" `isInfixOf` formatCliHelp False Nothing
        && "--no-color" `isInfixOf` formatCliHelp False (Just "build")

    noColorFlagOk =
      ( case partitionCliArgs False ["build", "--theme", "rasika", "--no-color"] of
          InvokeCommand (CmdBuild opts) -> cboThemeName opts == Just "plain"
          _ -> False
      )
        && ( case partitionCliArgs False ["replay", "a.jsonl", "--no-color"] of
               InvokeCommand (CmdReplay opts) -> roTheme opts == Just "plain"
               _ -> False
           )
        && ( case partitionCliArgs False ["timeline", "a.jsonl", "--no-color"] of
               InvokeCommand (CmdTimeline opts) -> toTheme opts == Just "plain"
               _ -> False
           )

    -- R-M04: validateTraceTargets catches ./foo vs foo
    rm04Ok =
      isLeft (validateTraceTargets (Just "./trace.jsonl") (Just "trace.jsonl"))
        && isLeft (validateTraceTargets (Just "a/./trace.jsonl") (Just "a/trace.jsonl"))

    -- R-M20: TOML section precedence [defaults] < [buildr] < [build] < top-level
    tomlDoc =
      T.unlines
        [ "keep-going = true"
        , "[defaults]"
        , "keep-going = false"
        , "explain-holes = true"
        , "[buildr]"
        , "explain-holes = false"
        , "[build]"
        , "theme = \"rasika\""
        ]
    rm20Ok = case parseTomlConfig tomlDoc of
      Right cfg ->
        cfgKeepGoing cfg == Just True
          && cfgExplainHoles cfg == Just False
          && cfgThemeName cfg == Just "rasika"
      Left _ -> False

    -- R-M21: formatExplanation zero-pads GHC codes
    expl = DiagnosticExplanation (SourceSpan "Foo.hs" 1 1 1 2) (Just 6617) "summary" [] Nothing
    rm21Ok = "GHC-06617" `T.isInfixOf` formatExplanation expl

    -- R-M22: Graph char literals & import safe; parseHiDiffs omits empty diffs
    charSrc = "x = '\"'\nimport safe qualified Data.List as L\nimport safe \"base\" Data.Maybe\n"
    imps = parseImports charSrc
    cleaned = stripHaskellComments "c = '\"' -- trailing comment\n"
    hiOut = parseHiDiffs "Considering whether compilation is required for Foo\n"
    rm22PureOk =
      ("Data.List", False) `elem` imps
        && ("Data.Maybe", False) `elem` imps
        && not ("trailing comment" `T.isInfixOf` cleaned)
        && null hiOut
        && classifyRebuildCause "Foo" hiOut == CauseUndetermined

  -- R-M22 IO: loadPlanJson returns Left on unreadable path (directory) instead of throwing
  tmpBase <- getTemporaryDirectory
  let planDir = tmpBase </> "buildr-tier5-test"
  (planErrOk, symlinkOk) <-
    bracket
      (createDirectoryIfMissing True planDir >> pure planDir)
      removeDirectoryRecursive
      ( \dir -> do
          -- Create a file named plan.json? No, pass dir itself? loadPlanJson checks doesFileExist.
          -- Use missing path for deterministic Left plus check graph symlink skip on POSIX.
          eMissing <- loadPlanJson (dir </> "missing-plan.json")
          let srcDir = dir </> "src"
          createDirectoryIfMissing True srcDir
          writeFile (srcDir </> "A.hs") "module A where\n"
          createSelfLink srcDir
          (files, _unreadable) <- discoverSourceFilesReport srcDir
          pure (isLeft eMissing, any ("A.hs" `isInfixOf`) files && not (any ("loop" `isInfixOf`) files))
      )

  let checks =
        [ ("R-M02 resolvePlanPath honors --builddir/--project-dir", rm02Ok)
        , ("R-M03 -V, subcommand help, findQueryArg skips values, help topics", rm03Ok)
        , ("R-M04 validateTraceTargets normalizes leading ./", rm04Ok)
        , ("R-M20 explicit TOML precedence order", rm20Ok)
        , ("R-M21 formatExplanation zero-pads GHC-06617", rm21Ok)
        , ("R-M22 char literal/import safe/empty hi-diffs", rm22PureOk)
        , ("R-M22 loadPlanJson returns Left on missing file", planErrOk)
        , ("R-H08 Graph.discoverSourceFilesReport skips symlink cycles", symlinkOk)
        , ("--no-color forces plain monochrome theme across build/replay/timeline", noColorFlagOk)
        ]
      failed = [nm | (nm, ok) <- checks, not ok]
  if null failed
    then pure True
    else do
      mapM_ (\nm -> putStrLn ("  FAIL [Tier5]: " <> nm)) failed
      pure False
