-- |
-- Module      : Buildr.Cli
-- Description : Unified command-line interface, argument partitioner, and native Cabal integration.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure CLI argument partitioning, native Cabal external command discovery (@cabal buildr@),
-- pass-through query handling, and orchestration routines for all execution modes.
module Buildr.Cli
  ( -- * Invocation & Query Types
    CabalQueryType (..)
  , Command (..)
  , BuildOpts (..)
  , CliBuildOpts (..)
  , defaultCliBuildOpts
  , WatchOpts (..)
  , WhyOpts (..)
  , ReplayOpts (..)
  , StatsOpts (..)
  , TestOpts (..)
  , ThemeOpts (..)
  , CliInvocation (..)

    -- * Interactive TUI State & Keyboard Controls
  , TuiState (..)
  , KeyEvent (..)
  , defaultTuiState
  , handleTuiKey

    -- * Pure Argument Partitioning
  , partitionCliArgs
  , isCabalQueryArg
  , parseJobSlots
  , validateTraceTargets

    -- * Console Effect
  , Console (..)
  , ioConsole

    -- * Execution & Routing
  , runBuildrCli
  , runCabalBuildrCli
  , executeInvocation
  , executeInvocationWith
  , executeCabalQuery
  , runCommand
  , runCommandWith
  , runBuild
  , runWatch
  , runWhy
  , runWhyWith
  , runReplay
  , runReplayWith
  , runStats
  , runStatsWith
  , runTheme
  , runThemeWith
  , runDoctor
  , runDoctorWith
  , resolveCompanionBinary

    -- * Watch Mode Helpers
  , isSourceFile
  , shouldIgnoreDirectory
  , scanSourceModTimes
  , hasFileChanges

    -- * Informational Formatting
  , DoctorStatus (..)
  , checkCabalVersionRange
  , checkGhcVersionRange
  , updateThemeInToml
  , formatCliHelp
  , formatCliVersion
  ) where

import Buildr.Analytics (buildReport, defaultAnalyticsOptions)
import Buildr.Cli.Args
  ( BuildOpts (..)
  , CabalQueryType (..)
  , CliBuildOpts (..)
  , CliInvocation (..)
  , Command (..)
  , ReplayOpts (..)
  , StatsOpts (..)
  , TestOpts (..)
  , ThemeOpts (..)
  , TimelineOpts (..)
  , WatchOpts (..)
  , WhyOpts (..)
  , buildrVersionString
  , defaultCliBuildOpts
  , formatCliHelp
  , formatCliVersion
  , isCabalQueryArg
  , parseJobSlots
  , partitionCliArgs
  , safeFirstLine
  , validateTraceTargets
  )
import Buildr.Cli.Build (loadThemeSpec, runBuild, runBuildResultToExitCode, runWatch)
import Buildr.Cli.Replay (runTimedReplay)
import Buildr.Cli.Toolchain
  ( CompilerSupport (..)
  , GhcCapabilities (..)
  , probeGhcCapabilities
  , resolveCompanionBinary
  )
import Buildr.Cli.Tui
  ( KeyEvent (..)
  , TuiState (..)
  , defaultTuiState
  , handleTuiKey
  )
import Buildr.Cli.Watch
  ( hasFileChanges
  , isSourceFile
  , scanSourceModTimes
  , shouldIgnoreDirectory
  )
import Buildr.Config
  ( BuildConfig (..)
  , ResolvedBuildConfig (..)
  , resolveEffectiveConfig
  )
import Buildr.Error (ConfigError (..), describeConfigError)
import Buildr.Event
  ( StreamFinality (..)
  , StreamValidationResult (..)
  , emptyStreamValidator
  , finishStreamValidator
  , stepStreamValidator
  )
import Buildr.Exception (tryIO, trySync)
import Buildr.Export (parseShell, renderChromeTrace, renderSarif, renderShellCompletion)
import Buildr.Hinsight (checkHinsightGate, formatGateNote)
import Buildr.History
  ( HistoryCache (hcEntries)
  , HistoryKey (hkModule)
  , ModuleTimingHistory (mthDurationsMs)
  , computeMedianAbsoluteError
  , computeMedianAbsolutePercentageError
  , countHistoricalOverruns
  , defaultHistoryPath
  , getHeaviestModules
  , getSlowestModules
  , loadHistoryCache
  )
import Buildr.Ipc
  ( IpcTransportKind (TransportUnixSocket, TransportWindowsNamedPipe)
  , detectIpcTransport
  , resolveIpcPath
  )
import Buildr.Model (foldEvents, initialModel)
import Buildr.Plan (formatRebuildDiff, parseHiDiffs)
import Buildr.Terminal
  ( TerminalCaps
      ( tcColorDepth
      , tcOsc8Hyperlinks
      , tcOsc9Progress
      , tcUndercurl
      )
  , TerminalDimensions (tdCols, tdRows)
  , detectTerminalCaps
  , getTerminalDimensions
  )
import Buildr.Text (renderBuildReportTextWithTheme)
import Buildr.Theme
  ( ColorDepth (..)
  , SemanticRole (..)
  , Theme (..)
  , builtinThemes
  , checkThemeContrast
  , getThemeByName
  , parseThemeToml
  , previewTheme
  , rasikaTheme
  , renderColorByDepth
  , themeColorOf
  )
import Buildr.Utf8 (readUtf8File, readUtf8Strict, writeFileAtomic)
import Buildr.View.Render (renderBuildSparkline)
import Buildr.View.Timeline (renderTimeline)
import Control.Monad (when)
import Data.ByteString.Char8 qualified as BSC8 (hGetLine)
import Data.ByteString.Lazy qualified as BSL (fromStrict, writeFile)
import Data.Char (isDigit)
import Data.List (intercalate)
import Data.Map.Strict qualified as Map (lookup, toList)
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T (breakOn, intercalate, isInfixOf, isPrefixOf, isSuffixOf, lines, null, pack, strip, stripStart, unlines)
import Data.Text.Encoding qualified as TE (encodeUtf8)
import Data.Text.IO qualified as TIO
  ( hPutStrLn
  , putStr
  , putStrLn
  )
import System.Directory (Permissions (executable), createDirectoryIfMissing, doesFileExist, getPermissions)
import System.Environment (getEnvironment)
import System.Exit
  ( ExitCode (..)
  , exitFailure
  , exitSuccess
  , exitWith
  )
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, IOMode (ReadMode), hIsEOF, hIsTerminalDevice, stderr, stdin, stdout, withFile)
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , proc
  , readCreateProcessWithExitCode
  , readProcessWithExitCode
  , waitForProcess
  )
import Text.Read (readMaybe)

-- | Console output sink record for testable CLI command execution.
data Console = Console
  { conOut :: Text -> IO ()
  , conOutLn :: Text -> IO ()
  , conErrLn :: Text -> IO ()
  }

-- | Default production console writing to @stdout@ and @stderr@.
ioConsole :: Console
ioConsole =
  Console
    { conOut = TIO.putStr
    , conOutLn = TIO.putStrLn
    , conErrLn = TIO.hPutStrLn stderr
    }

-- | Direct execution entry point for standalone @buildr@ binary.
runBuildrCli :: [String] -> IO ()
runBuildrCli args =
  executeInvocation False (partitionCliArgs False args)

-- | Direct execution entry point for native Cabal external command @cabal-buildr@.
runCabalBuildrCli :: [String] -> IO ()
runCabalBuildrCli args =
  executeInvocation True (partitionCliArgs True args)

-- | Executes a parsed invocation according to CLI dispatch rules.
executeInvocation :: Bool -> CliInvocation -> IO ()
executeInvocation = executeInvocationWith ioConsole

-- | Executes a parsed invocation using the provided 'Console' sink.
executeInvocationWith :: Console -> Bool -> CliInvocation -> IO ()
executeInvocationWith con isPlugin = \case
  InvokeCabalQuery qtype cabalArgs ->
    executeCabalQuery qtype cabalArgs
  InvokeCommand cmd ->
    runCommandWith con cmd
  InvokeHelp maybeTopic -> do
    conOutLn con (T.pack (formatCliHelp isPlugin maybeTopic))
    exitSuccess
  InvokeVersion -> do
    conOutLn con (T.pack formatCliVersion)
    exitSuccess
  InvokeFailure errText -> do
    conErrLn con errText
    exitWith (ExitFailure 2)

-- | Executes informational and query operations directly through Cabal.
executeCabalQuery :: CabalQueryType -> [String] -> IO ()
executeCabalQuery qtype args = do
  let cabalArgs = case qtype of
        QueryNumericVersion -> ["--numeric-version"]
        _ -> "build" : args
      cabalProc =
        (proc "cabal" cabalArgs)
          { std_in = Inherit
          , std_out = Inherit
          , std_err = Inherit
          }
  (_, _, _, ph) <- createProcess cabalProc
  code <- waitForProcess ph
  exitWith code

-- | Executes the selected CLI command.
runCommand :: Command -> IO ()
runCommand = runCommandWith ioConsole

-- | Executes the selected CLI command using the provided 'Console' sink.
runCommandWith :: Console -> Command -> IO ()
runCommandWith con = \case
  CmdDoctor -> runDoctorWith con
  CmdTest opts -> runTestWith con opts
  CmdCompletions sh -> case parseShell (T.pack sh) of
    Left err -> do
      conErrLn con err
      exitWith (ExitFailure 2)
    Right shell -> conOut con (renderShellCompletion shell)
  CmdReplay opts -> runReplayWith con opts
  CmdTimeline opts -> runTimelineWith con opts
  CmdBuild cliOpts -> do
    when (isJust (cboViewMode cliOpts)) $
      conErrLn con "buildr: warning: --view is deprecated; buildr now uses the unified drill-down view"
    let cliConfig =
          BuildConfig
            { cfgViewMode = cboViewMode cliOpts
            , cfgErrorStyle = cboErrorStyle cliOpts
            , cfgKeepGoing = cboKeepGoing cliOpts
            , cfgExplainHoles = cboExplainHoles cliOpts
            , cfgThemeName = cboThemeName cliOpts
            }
    res <- resolveEffectiveConfig cliConfig
    case res of
      Left err -> do
        conErrLn con (describeConfigError err)
        exitWith (ExitFailure 2)
      Right resolved -> do
        let opts =
              BuildOpts
                { boViewMode = resViewMode resolved
                , boErrorStyle = resErrorStyle resolved
                , boKeepGoing = resKeepGoing resolved
                , boExplainHoles = resExplainHoles resolved
                , boJsonSink = cboJsonSink cliOpts
                , boRecordFile = cboRecordFile cliOpts
                , boSarifFile = cboSarifFile cliOpts
                , boChromeTraceFile = cboChromeTraceFile cliOpts
                , boThemeName = resThemeName resolved
                , boTargets = cboTargets cliOpts
                , boCabalArgs = cboCabalArgs cliOpts
                , boSummary = cboSummary cliOpts
                , boNoWait = cboNoWait cliOpts
                }
        buildRes <- runBuild opts
        exitWith (runBuildResultToExitCode buildRes)
  CmdWatch (WatchOpts targets) -> runWatch targets
  CmdWhy (WhyOpts modName maybeUnit) -> runWhyWith con modName maybeUnit
  CmdStats (StatsOpts maybeDir) -> runStatsWith con maybeDir
  CmdTheme (ThemeOpts subargs) -> runThemeWith con subargs

-- | Severity for an individual @buildr doctor@ environment check.
data DoctorStatus
  = DocPass
  | DocWarning
  | DocBlocker
  deriving stock (Eq, Show)

-- | Parse @(major, minor)@ from a numeric version string like @"3.16.1.0"@.
parseMajorMinor :: String -> Maybe (Int, Int)
parseMajorMinor str =
  let (majS, rest) = span isDigit str
   in case (readMaybe majS, rest) of
        (Just maj, '.' : r) ->
          let minS = takeWhile isDigit r
           in (\mn -> (maj, mn)) <$> readMaybe minS
        (Just maj, _) -> Just (maj, 0)
        _ -> Nothing

-- | Validate Cabal version falls in supported range @3.12@ through @3.16@.
checkCabalVersionRange :: String -> Either ConfigError Text
checkCabalVersionRange verStr = case parseMajorMinor verStr of
  Just (3, mn) | mn >= 12 && mn <= 16 -> Right (T.pack verStr)
  _ -> Left (ConfigUnsupportedCabalVersion (T.pack verStr))

-- | Validate GHC version is @>= 9.10@.
checkGhcVersionRange :: String -> Either ConfigError Text
checkGhcVersionRange verStr = case parseMajorMinor verStr of
  Just (maj, mn) | maj > 9 || (maj == 9 && mn >= 10) -> Right (T.pack verStr)
  _ -> Left (ConfigUnsupportedGhcVersion (T.pack verStr))

-- | Updates or inserts top-level @theme = "<name>"@ in a TOML file without
-- appending inside an unrelated @[section]@.
updateThemeInToml :: Text -> Text -> Text
updateThemeInToml newTheme content =
  let rawLines = T.lines content
      isThemeLine l =
        let stripped = T.stripStart l
            (k, rest) = T.breakOn "=" stripped
         in T.strip k == "theme" && not (T.null rest)
      isSectionHeader l =
        let s = T.strip l
         in T.isPrefixOf "[" s && T.isSuffixOf "]" s
      (topPart, secPart) = break isSectionHeader rawLines
      cleanedTop = filter (not . isThemeLine) topPart
      themeLine = "theme = \"" <> newTheme <> "\""
      -- Trim trailing blank lines in top section before inserting, preserving separation.
      trimmedTop = reverse (dropWhile (T.null . T.strip) (reverse cleanedTop))
      updated =
        if null secPart
          then trimmedTop <> [themeLine]
          else trimmedTop <> [themeLine, ""] <> secPart
   in T.unlines updated

roundTo1dp :: Double -> Double
roundTo1dp x = fromIntegral (round (x * 10.0) :: Int) / 10.0

-- | Environment diagnostic and compatibility validator.
runDoctor :: IO ()
runDoctor = runDoctorWith ioConsole

paintWith :: TerminalCaps -> Theme -> SemanticRole -> Text -> Text
paintWith caps theme role txt
  | themeName theme == "plain" || tcColorDepth caps == DepthMonochrome || T.null txt = txt
  | otherwise =
      let code = renderColorByDepth (tcColorDepth caps) (themeColorOf theme role) role
       in if T.null code then txt else code <> txt <> "\ESC[0m"

-- | Runs @cabal test@ and renders results in the active @buildr@ theme
-- (honouring @--no-color@, @NO_COLOR@, and @TERM=dumb@).
runTestWith :: Console -> TestOpts -> IO ()
runTestWith con (TestOpts cliTheme rawArgs) = do
  caps <- detectTerminalCaps
  eTheme <- maybe (pure (Right rasikaTheme)) loadThemeSpec cliTheme
  theme <- case eTheme of
    Right t -> pure t
    Left err -> conErrLn con ("buildr test: " <> err) >> exitWith (ExitFailure 2)
  let p = paintWith caps theme
      hasShowDetails = any (("--test-show-details" `T.isPrefixOf`) . T.pack) rawArgs
      cabalArgs =
        ["test"]
          <> ["--test-show-details=direct" | not hasShowDetails]
          <> rawArgs
  conOutLn con (p RoleChromeTextStrong "buildr  " <> p RoleStateCompiling "◐ TEST  " <> p RoleChromeMuted (T.intercalate " " (map T.pack cabalArgs)))
  eRes <- tryIO (readProcessWithExitCode "cabal" cabalArgs "")
  case eRes of
    Left err -> do
      conErrLn con (p RoleDiagError ("buildr test: failed to invoke cabal: " <> T.pack (show err)))
      exitFailure
    Right (exitCode, outStr, errStr) -> do
      let allLines = T.lines (T.pack outStr) <> filter (not . T.null . T.strip) (T.lines (T.pack errStr))
          styleLine ln
            | "Test suite " `T.isPrefixOf` ln && ": PASS" `T.isInfixOf` ln = p RoleStateDone ("  ● " <> ln)
            | "Test suite " `T.isPrefixOf` ln && ": FAIL" `T.isInfixOf` ln = p RoleStateFailed ("  ✖ " <> ln)
            | "Test suite " `T.isPrefixOf` ln && ": RUNNING" `T.isInfixOf` ln = p RoleStateCompiling ("  ◐ " <> ln)
            | "PASS" `T.isInfixOf` ln || "OK" `T.isInfixOf` ln = p RoleStateDone ("  " <> ln)
            | "FAIL" `T.isInfixOf` ln || "error:" `T.isInfixOf` ln || "Error:" `T.isInfixOf` ln = p RoleStateFailed ("  " <> ln)
            | "Running " `T.isPrefixOf` ln = p RoleChromeAccent ("  " <> ln)
            | "Build profile:" `T.isPrefixOf` ln || "Resolving" `T.isPrefixOf` ln = p RoleChromeMuted ("  " <> ln)
            | otherwise = p RoleChromeText ("  " <> ln)
      mapM_ (conOutLn con . styleLine) allLines
      case exitCode of
        ExitSuccess -> conOutLn con (p RoleStateDone "● TEST SUCCESS")
        ExitFailure c -> conOutLn con (p RoleStateFailed ("✖ TEST FAILED (exit " <> T.pack (show c) <> ")"))
      exitWith exitCode

-- | Environment diagnostic using the provided 'Console' sink.
runDoctorWith :: Console -> IO ()
runDoctorWith con = do
  caps <- detectTerminalCaps
  let p = paintWith caps rasikaTheme
  conOutLn con (p RoleChromeTextStrong "buildr  " <> p RoleChromeAccent "doctor" <> p RoleChromeMuted " · environment health check")
  resCabal <- trySync (readProcessWithExitCode "cabal" ["--numeric-version"] "")
  resGhc <- trySync (readProcessWithExitCode "ghc" ["--numeric-version"] "")
  let cabalVer = case resCabal of
        Right (ExitSuccess, out, _) -> safeFirstLine out
        _ -> "not found"
      ghcVer = case resGhc of
        Right (ExitSuccess, out, _) -> safeFirstLine out
        _ -> "not found"

  let cabalCheck = case resCabal of
        Right (ExitSuccess, _, _) -> case checkCabalVersionRange cabalVer of
          Right _ -> (DocPass, "cabal-install", T.pack cabalVer <> " (supported range: 3.12-3.16)")
          Left err -> (DocWarning, "cabal-install", describeConfigError err <> " (outside tested range 3.12-3.16)")
        _ -> (DocBlocker, "cabal-install", "not found on PATH (required: 3.12-3.16)")

  ghcCaps <- probeGhcCapabilities
  let capsSummary =
        "json-diagnostics="
          <> (if gcSupportsJsonDiags ghcCaps then "yes" else "no")
          <> ", timings="
          <> (if gcSupportsTimings ghcCaps then "yes" else "no")
          <> ", jobserver-v2="
          <> (if gcSupportsJobserverV2 ghcCaps then "yes" else "no")
      ghcCheck = case resGhc of
        Right (ExitSuccess, _, _) -> case gcSupport ghcCaps of
          SupportFull -> (DocPass, "GHC", T.pack ghcVer <> " (" <> capsSummary <> ")")
          SupportDegraded reason -> (DocWarning, "GHC", reason)
          SupportUnknown reason -> (DocWarning, "GHC", reason <> "; passthrough fallback active")
        _ -> (DocBlocker, "GHC", "not found on PATH (required: >= 9.10)")

  let checkExec path = do
        ex <- doesFileExist path
        if not ex
          then pure False
          else either (const False) executable <$> tryIO (getPermissions path)
  -- Check cabal-buildr discovery on PATH or companion directory
  cabalBuildrCandidate <- resolveCompanionBinary "cabal-buildr"
  cabalBuildrExists <- checkExec cabalBuildrCandidate
  let pluginCheck =
        if cabalBuildrExists
          then (DocPass, "cabal-buildr", T.pack cabalBuildrCandidate <> " ('cabal buildr' ready)")
          else (DocWarning, "cabal-buildr", "not found on PATH (run 'cabal install' to enable 'cabal buildr')")

  -- Check buildr-ghc transparent compiler wrapper on PATH or companion directory
  wrapperPath <- resolveCompanionBinary "buildr-ghc"
  wrapperExists <- checkExec wrapperPath
  let wrapperCheck =
        if wrapperExists
          then (DocPass, "buildr-ghc", T.pack wrapperPath <> " (compiler wrapper ready)")
          else (DocBlocker, "buildr-ghc", "not found on PATH or beside buildr (run 'cabal install' or add buildr-ghc to PATH)")

  let checks = [cabalCheck, ghcCheck, pluginCheck, wrapperCheck]
      statusTag = \case
        DocPass -> p RoleStateDone "[PASS]"
        DocWarning -> p RoleDiagWarning "[WARN]"
        DocBlocker -> p RoleStateFailed "[BLOCKER]"
  mapM_
    ( \(st, name, detail) ->
        conOutLn con ("  " <> statusTag st <> " " <> p RoleChromeTextStrong name <> p RoleChromeMuted ": " <> p RoleChromeText detail)
    )
    checks

  -- Check IPC transport abstraction
  let sampleIpcPath = resolveIpcPath "health-check"
      ipcTransport = detectIpcTransport sampleIpcPath
      ipcDesc = case ipcTransport of
        TransportWindowsNamedPipe -> "Windows Named Pipe per session (\\\\.\\pipe\\buildr-<session>; untested on Windows)"
        TransportUnixSocket -> "Unix domain socket per session, in a private (0700) per-user directory"
  conOutLn con (p RoleChromeMuted "  IPC transport: " <> p RoleChromeText ipcDesc)

  -- Check Terminal Dimensions and VT Sequence Capabilities
  dims <- getTerminalDimensions
  conOutLn con (p RoleChromeMuted "  Terminal size: " <> p RoleChromeText (T.pack (show (tdCols dims)) <> " cols x " <> T.pack (show (tdRows dims)) <> " rows"))
  let colorDesc = case tcColorDepth caps of
        DepthTrueColor24 -> "24-bit TrueColor"
        DepthPalette256 -> "ANSI 256 color (automatic downgrade)"
        DepthAnsi16 -> "ANSI 16 color (high-intensity)"
        DepthMonochrome -> "monochrome (NO_COLOR set)"
  conOutLn con (p RoleChromeMuted "  Color support: " <> p RoleChromeAccent colorDesc)
  let vtFeatures =
        filter
          (not . null)
          [ if tcOsc8Hyperlinks caps then "OSC 8 Hyperlinks" else ""
          , if tcOsc9Progress caps then "OSC 9;4 Taskbar Progress" else ""
          , if tcUndercurl caps then "SGR 4:3 Undercurl" else ""
          ]
      vtDesc = if null vtFeatures then "standard ANSI escapes" else intercalate ", " vtFeatures
  conOutLn con (p RoleChromeMuted "  VT features:   " <> p RoleChromeText (T.pack vtDesc))

  -- hinsight exact version gate verification
  gate <- checkHinsightGate (T.pack ghcVer)
  conOutLn con (p RoleChromeMuted "  hinsight:      " <> p RoleChromeText (formatGateNote gate))

  let blockers = length [() | (DocBlocker, _, _) <- checks]
      warnings = length [() | (DocWarning, _, _) <- checks]
  if blockers > 0
    then do
      conErrLn con ("buildr doctor: " <> T.pack (show blockers) <> " blocker(s), " <> T.pack (show warnings) <> " warning(s).")
      exitFailure
    else
      if warnings > 0
        then conOutLn con ("Environment usable with " <> T.pack (show warnings) <> " warning(s).")
        else conOutLn con "Environment is ready for buildr."

-- | Streams an Event Protocol v1 JSONL trace line-by-line so large traces do
-- not require buffering the entire raw file in memory (R-M05).
validateHandle :: Handle -> IO StreamValidationResult
validateHandle h = go emptyStreamValidator
 where
  go !esv = do
    eof <- hIsEOF h
    if eof
      then pure (finishStreamValidator esv)
      else do
        line <- BSC8.hGetLine h
        go (stepStreamValidator esv line)

-- | Renders a slot-by-time lane timeline from a recorded Event Protocol v1 trace.
runTimelineWith :: Console -> TimelineOpts -> IO ()
runTimelineWith con (TimelineOpts filePath mWidth cliTheme) = do
  eVr <-
    tryIO $
      if filePath == "-"
        then validateHandle stdin
        else withFile filePath ReadMode validateHandle
  vr <- case eVr of
    Left err -> conErrLn con ("buildr timeline: failed to read " <> T.pack filePath <> ": " <> T.pack (show err)) >> exitFailure
    Right r -> pure r
  let events = svrAcceptedEvents vr
      isTsRegress a = "timestamp regression" `T.isInfixOf` a
      tsCount = length (filter isTsRegress (svrAnomalies vr))
      otherAnoms = filter (not . isTsRegress) (svrAnomalies vr)
      tsNote =
        [ "note: " <> T.pack (show tsCount) <> " timestamp regression(s) kept in seq order"
        | tsCount > 0
        ]
      displayAnoms = otherAnoms <> tsNote
  mapM_ (\a -> conErrLn con ("buildr timeline: " <> a)) (take 10 displayAnoms)
  if null events
    then conErrLn con "buildr timeline: no valid Event Protocol v1 events decoded." >> exitFailure
    else do
      dims <- getTerminalDimensions
      caps <- detectTerminalCaps
      let cols = max 30 (fromMaybe (tdCols dims) mWidth)
      eTheme <- maybe (pure (Right rasikaTheme)) loadThemeSpec cliTheme
      theme <- case eTheme of
        Right t -> pure t
        Left err -> conErrLn con ("buildr timeline: " <> err) >> exitWith (ExitFailure 2)
      conOut con (renderTimeline caps theme cols events)

-- | Replays a recorded Event Protocol v1 JSON log file using resolved theme and terminal capabilities.
runReplay :: ReplayOpts -> IO ()
runReplay = runReplayWith ioConsole

-- | Replays a recorded Event Protocol v1 JSON log file using the provided 'Console' sink.
runReplayWith :: Console -> ReplayOpts -> IO ()
runReplayWith con (ReplayOpts filePath viewMode isLanes cliTheme speed startPaused finalOnly sarifOut chromeOut)
  | isLanes && (isJust sarifOut || isJust chromeOut) = do
      conErrLn con "buildr replay: --lanes cannot be combined with --sarif or --chrome-trace"
      exitWith (ExitFailure 2)
  | isLanes = runTimelineWith con (TimelineOpts filePath Nothing cliTheme) >> exitSuccess
  | otherwise = do
      eVr <-
        tryIO $
          if filePath == "-"
            then validateHandle stdin
            else withFile filePath ReadMode validateHandle
      vr <- case eVr of
        Left err -> conErrLn con ("buildr replay: failed to read " <> T.pack filePath <> ": " <> T.pack (show err)) >> exitFailure
        Right r -> pure r
      let events = svrAcceptedEvents vr
      -- no silent loss: report malformed lines, unknown kinds, and protocol anomalies
      mapM_ (\a -> conErrLn con ("buildr replay: " <> a)) (take 10 (svrAnomalies vr))
      when (length (svrAnomalies vr) > 10) $
        conErrLn con ("buildr replay: ... and " <> T.pack (show (length (svrAnomalies vr) - 10)) <> " more protocol anomaly(ies)")
      case svrFinality vr of
        StreamIncomplete msg -> conErrLn con ("buildr replay: trace incomplete (" <> msg <> ")")
        StreamComplete -> pure ()
      if null events
        then do
          conErrLn con "buildr replay: no valid Event Protocol v1 events decoded from log."
          exitFailure
        else do
          let partialConfig =
                BuildConfig
                  { cfgViewMode = Just viewMode
                  , cfgErrorStyle = Nothing
                  , cfgKeepGoing = Nothing
                  , cfgExplainHoles = Nothing
                  , cfgThemeName = cliTheme
                  }
          resConfig <- resolveEffectiveConfig partialConfig
          theme <- case resConfig of
            Right resolved -> case resThemeName resolved of
              Just t -> do
                eT <- loadThemeSpec t
                case eT of
                  Right th -> pure th
                  Left err -> conErrLn con ("buildr replay: " <> err) >> exitWith (ExitFailure 2)
              Nothing -> pure rasikaTheme
            Left err -> do
              conErrLn con (describeConfigError err)
              exitWith (ExitFailure 2)

          caps <- detectTerminalCaps
          outTty <- hIsTerminalDevice stdout
          inTty <- hIsTerminalDevice stdin
          let finalModel = foldEvents initialModel events
          if finalOnly || not outTty || not inTty
            then do
              let out = renderBuildReportTextWithTheme caps theme (buildReport defaultAnalyticsOptions finalModel)
              conOut con (if "\n" `T.isSuffixOf` out then out else out <> "\n")
            else runTimedReplay caps theme viewMode speed startPaused events
          mapM_
            ( \p -> do
                eWrite <- tryIO $ do
                  createDirectoryIfMissing True (takeDirectory p)
                  BSL.writeFile p (renderSarif (T.pack buildrVersionString) finalModel)
                case eWrite of
                  Left err -> conErrLn con ("buildr replay: failed to write SARIF '" <> T.pack p <> "': " <> T.pack (show err)) >> exitFailure
                  Right () -> pure ()
            )
            sarifOut
          mapM_
            ( \p -> do
                eWrite <- tryIO $ do
                  createDirectoryIfMissing True (takeDirectory p)
                  BSL.writeFile p (renderChromeTrace events)
                case eWrite of
                  Left err -> conErrLn con ("buildr replay: failed to write Chrome trace '" <> T.pack p <> "': " <> T.pack (show err)) >> exitFailure
                  Right () -> pure ()
            )
            chromeOut
          exitSuccess

-- | Why mode showing rebuild reasons and interface diffs.
runWhy :: String -> Maybe String -> IO ()
runWhy = runWhyWith ioConsole

-- | Why mode using the provided 'Console' sink.
runWhyWith :: Console -> String -> Maybe String -> IO ()
runWhyWith con modName maybeUnit = do
  caps <- detectTerminalCaps
  let p = paintWith caps rasikaTheme
  conOutLn con (p RoleChromeTextStrong "buildr  " <> p RoleChromeAccent "why" <> p RoleChromeMuted (" · rebuild reasons for " <> T.pack modName))
  case maybeUnit of
    Just u | "-" `T.isPrefixOf` T.pack u -> do
      conErrLn con (p RoleDiagError ("buildr why: invalid unit target '" <> T.pack u <> "' (must not start with '-')"))
      exitWith (ExitFailure 2)
    _ -> pure ()
  curEnv <- getEnvironment
  let whyEnv = ("BUILDR_WHY", "1") : curEnv
      unitArgs = maybeToList maybeUnit
      cabalArgs = ["build", "--ghc-options=-ddump-hi-diffs"] <> unitArgs
      cabalProc = (proc "cabal" cabalArgs){env = Just whyEnv}
  eRes <- tryIO (readCreateProcessWithExitCode cabalProc "")
  case eRes of
    Left err -> do
      conErrLn con (p RoleDiagError ("buildr why: failed to invoke cabal: " <> T.pack (show err)))
      exitFailure
    Right (exitCode, stdoutStr, stderrStr) -> do
      let fullOutput = T.pack (stdoutStr <> "\n" <> stderrStr)
          diffs = parseHiDiffs fullOutput
      conOut con (p RoleChromeText (formatRebuildDiff (T.pack modName) diffs))
      exitWith exitCode

-- | Stats mode displaying estimate accuracy and timing statistics.
runStats :: Maybe FilePath -> IO ()
runStats = runStatsWith ioConsole

-- | Stats mode using the provided 'Console' sink.
runStatsWith :: Console -> Maybe FilePath -> IO ()
runStatsWith con maybeDir = do
  caps <- detectTerminalCaps
  let p = paintWith caps rasikaTheme
  histPath <- case maybeDir of
    Just d -> pure (d </> "history.json")
    Nothing -> defaultHistoryPath
  cache <- loadHistoryCache histPath
  let entries = Map.toList (hcEntries cache)
  conOutLn con (p RoleChromeTextStrong "buildr  " <> p RoleChromeAccent "stats" <> p RoleChromeMuted " · timing & estimate accuracy")
  conOutLn con (p RoleChromeMuted "  History file: " <> p RoleDiagFilename (T.pack histPath))
  conOutLn con (p RoleChromeMuted "  Recorded modules: " <> p RoleChromeText (T.pack (show (length entries))))
  conOutLn con (p RoleChromeAccent "\n  Slowest modules (median compile time)")
  let slowest = take 5 (getSlowestModules cache)
  if null slowest
    then conOutLn con (p RoleChromeMuted "    No module timings recorded yet.")
    else
      mapM_
        ( \(k, dur) -> do
            let trend = case Map.lookup k (hcEntries cache) of
                  Just entry
                    | not (null (mthDurationsMs entry)) ->
                        let samples = reverse (mthDurationsMs entry)
                         in "  "
                              <> p RoleChromeAccent (renderBuildSparkline samples)
                              <> p
                                RoleChromeMuted
                                ( " ("
                                    <> T.pack (show (length samples))
                                    <> (if length samples == 1 then " run)" else " runs)")
                                )
                  _ -> ""
            conOutLn con ("    " <> p RoleSynType (hkModule k) <> p RoleChromeMuted ": " <> p RoleDiagFilename (T.pack (show dur) <> " ms") <> trend)
        )
        slowest
  conOutLn con (p RoleChromeAccent "\n  Heaviest modules (peak allocation)")
  let heaviest = take 5 (getHeaviestModules cache)
  if null heaviest
    then conOutLn con (p RoleChromeMuted "    No module allocations recorded yet.")
    else mapM_ (\(k, bytes) -> conOutLn con ("    " <> p RoleSynType (hkModule k) <> p RoleChromeMuted ": " <> p RoleDiagFilename (T.pack (show (bytes `div` 1048576)) <> " MB"))) heaviest

  conOutLn con (p RoleChromeAccent "\n  Estimate quality & accuracy")
  let mMae = computeMedianAbsoluteError cache
      mMape = computeMedianAbsolutePercentageError cache
      overruns = countHistoricalOverruns cache
  case (mMae, mMape) of
    (Just mae, Just mape) -> do
      let maeVal = roundTo1dp mae
          mapeVal = roundTo1dp mape
      conOutLn con (p RoleChromeMuted "    Median Absolute Error (MAE):      " <> p RoleChromeText (T.pack (show maeVal) <> " ms"))
      conOutLn con (p RoleChromeMuted "    Median Absolute Pct Error (MAPE): " <> p RoleChromeText (T.pack (show mapeVal) <> "%"))
      let b6Status =
            if mapeVal < 20.0
              then p RoleStateDone "PASS (< 20.0% error target)"
              else p RoleStateFailed "FAIL (>= 20.0% error target)"
      conOutLn con (p RoleChromeMuted "    Benchmark Criterion B6 Status:    " <> b6Status)
    _ -> conOutLn con (p RoleChromeMuted "    Estimate Accuracy (MAE / MAPE):   Insufficient historical samples (requires >= 2 runs per module)")
  conOutLn con (p RoleChromeMuted "    Historical Overruns (> 1.5x):     " <> p (if overruns > 0 then RoleStateOverrun else RoleChromeText) (T.pack (show overruns) <> " occurrences recorded"))

-- | Theme management subcommand router.
runTheme :: [String] -> IO ()
runTheme = runThemeWith ioConsole

-- | Theme management subcommand router using the provided 'Console' sink.
runThemeWith :: Console -> [String] -> IO ()
runThemeWith con = \case
  [] -> do
    conOutLn con "Available themes: "
    mapM_ (conOutLn con . ("  * " <>) . themeName) builtinThemes
  ("list" : _) -> do
    conOutLn con "Available themes: "
    mapM_ (conOutLn con . ("  * " <>) . themeName) builtinThemes
  ("preview" : name : _) -> do
    isFile <- doesFileExist name
    if isFile
      then do
        eContent <- tryIO (readUtf8File name)
        case eContent of
          Left err -> do
            conErrLn con ("Failed to read theme TOML file '" <> T.pack name <> "': " <> T.pack (show err))
            exitFailure
          Right content -> case parseThemeToml content of
            Left err -> do
              conErrLn con ("Failed to parse theme TOML file '" <> T.pack name <> "': " <> err)
              exitFailure
            Right t -> conOut con (previewTheme t)
      else case getThemeByName (T.pack name) of
        Just t -> conOut con (previewTheme t)
        Nothing -> do
          conErrLn con ("Unknown theme or file not found: " <> T.pack name)
          exitFailure
  ["preview"] ->
    conOut con (previewTheme rasikaTheme)
  ("check" : name : _) -> do
    let printAndVerify label t = do
          conOutLn con ("Checking contrast ratios for " <> label <> " against WCAG 2.1 (minimum 4.5:1):")
          let results = checkThemeContrast t
              anyFailed = any (\(_, _, pass) -> not pass) results
          mapM_
            ( \(role, ratio, pass) ->
                let status = if pass then "PASS" else "FAIL"
                    ratioVal = roundTo1dp ratio
                    ratioStr = T.pack (show ratioVal) <> ":1"
                 in conOutLn con ("  [" <> status <> "] " <> role <> ": " <> ratioStr)
            )
            results
          when anyFailed exitFailure
    isFile <- doesFileExist name
    if isFile
      then do
        eContent <- tryIO (readUtf8File name)
        case eContent of
          Left err -> do
            conErrLn con ("Failed to read theme TOML file '" <> T.pack name <> "': " <> T.pack (show err))
            exitFailure
          Right content -> case parseThemeToml content of
            Left err -> do
              conErrLn con ("Failed to parse theme TOML file '" <> T.pack name <> "': " <> err)
              exitFailure
            Right t -> printAndVerify ("theme file '" <> T.pack name <> "'") t
      else case getThemeByName (T.pack name) of
        Just t -> printAndVerify ("theme '" <> T.pack name <> "'") t
        Nothing -> do
          conErrLn con ("Unknown theme or file not found: " <> T.pack name)
          exitFailure
  ["check"] ->
    runThemeWith con ["check", "rasika"]
  ("use" : name : _) ->
    case getThemeByName (T.pack name) of
      Just _ -> do
        let projectConfPath = "buildr.toml"
        exists <- doesFileExist projectConfPath
        updated <-
          if exists
            then do
              eContent <- readUtf8Strict projectConfPath
              case eContent of
                Left err -> do
                  conErrLn con ("Refusing to rewrite non-UTF-8 " <> T.pack projectConfPath <> ": " <> err)
                  exitFailure
                Right content -> pure (updateThemeInToml (T.pack name) content)
            else pure ("# buildr project configuration\ntheme = \"" <> T.pack name <> "\"\n")
        eWrite <- tryIO (writeFileAtomic projectConfPath (BSL.fromStrict (TE.encodeUtf8 updated)))
        case eWrite of
          Left err -> do
            conErrLn con ("Failed to persist active theme to " <> T.pack projectConfPath <> ": " <> T.pack (show err))
            exitFailure
          Right () ->
            conOutLn con ("Active theme set to: " <> T.pack name <> " (persisted to " <> T.pack projectConfPath <> ")")
      Nothing -> do
        let accepted = T.intercalate ", " (map themeName builtinThemes)
        conErrLn con ("Unknown theme: " <> T.pack name <> ". Available themes: " <> accepted)
        exitFailure
  (other : _) -> do
    conErrLn con ("Unknown theme command: " <> T.pack other <> ". Use 'list', 'preview', 'check', or 'use'.")
    exitFailure
