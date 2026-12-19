-- |
-- Module      : Buildr.Cli
-- Description : Unified command-line interface, argument partitioner, and native Cabal integration.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure CLI argument partitioning, native Cabal external command discovery (@cabal buildr@),
-- pass-through query handling (§18), and orchestration routines for all execution modes.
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
  , ThemeOpts (..)
  , CliInvocation (..)
    -- * Interactive TUI State & Keyboard Controls (§12.6)
  , TuiState (..)
  , KeyEvent (..)
  , defaultTuiState
  , handleTuiKey
    -- * Pure Argument Partitioning (§18)
  , partitionCliArgs
  , isCabalQueryArg
  , parseJobSlots
  , validateTraceTargets
    -- * Execution & Routing
  , runBuildrCli
  , runCabalBuildrCli
  , executeInvocation
  , executeCabalQuery
  , runCommand
  , runBuild
  , runWatch
  , runWhy
  , runReplay
  , runStats
  , runTheme
  , runDoctor
  , resolveCompanionBinary
    -- * Watch Mode Helpers (§18)
  , isSourceFile
  , shouldIgnoreDirectory
  , scanSourceModTimes
  , hasFileChanges
    -- * Informational Formatting
  , formatCliHelp
  , formatCliVersion
  ) where

import Buildr.Utf8 (readUtf8File, writeUtf8File)
import Buildr.Cli.Args
    ( CliInvocation(..),
      Command(..),
      ThemeOpts(..),
      StatsOpts(..),
      ReplayOpts(..),
      WhyOpts(..),
      WatchOpts(..),
      CliBuildOpts(..),
      BuildOpts(..),
      CabalQueryType(..),
      defaultCliBuildOpts,
      isCabalQueryArg,
      parseJobSlots,
      partitionCliArgs,
      validateTraceTargets,
      formatCliHelp,
      formatCliVersion,
      safeFirstLine )
import Buildr.Cli.Build ( runBuild, runBuildResultToExitCode, runWatch )
import Buildr.Cli.Replay ( runTimedReplay )
import Buildr.Cli.Toolchain ( resolveCompanionBinary )
import Buildr.Cli.Tui
    ( KeyEvent(..), TuiState(..), defaultTuiState, handleTuiKey )
import Buildr.Cli.Watch
    ( isSourceFile,
      shouldIgnoreDirectory,
      scanSourceModTimes,
      hasFileChanges )
import Buildr.Config
    ( BuildConfig(..),
      ResolvedBuildConfig(..),
      resolveEffectiveConfig )
import Buildr.Dashboard ( dashboardOptionsFromEvents, renderDashboard )
import Buildr.Error ( describeConfigError )
import Buildr.Event ( StreamFinality (..), StreamValidationResult (..), validateEventLines )
import Buildr.Hinsight ( checkHinsightGate, formatGateNote )
import Buildr.History
    ( computeMedianAbsoluteError,
      computeMedianAbsolutePercentageError,
      countHistoricalOverruns,
      defaultHistoryPath,
      getHeaviestModules,
      getSlowestModules,
      loadHistoryCache,
      HistoryCache(hcEntries),
      HistoryKey(hkModule) )
import Buildr.Ipc
    ( detectIpcTransport,
      resolveIpcPath,
      IpcTransportKind(TransportUnixSocket, TransportWindowsNamedPipe) )
import Buildr.Model ( BuildFinality (FinalInterrupted), bmFinality, foldEvents, initialModel )
import Buildr.Plan ( formatRebuildDiff, parseHiDiffs )
import Buildr.Terminal
    ( detectTerminalCaps,
      effectiveViewMode,
      getTerminalDimensions,
      TerminalCaps(tcUndercurl, tcColorDepth, tcOsc8Hyperlinks,
                   tcOsc9Progress),
      TerminalDimensions(tdRows, tdCols) )
import Buildr.Theme
    ( ColorDepth(..),
      Theme(..),
      builtinThemes,
      checkThemeContrast,
      getThemeByName,
      parseThemeToml,
      previewTheme,
      rasikaTheme )
import Buildr.View ( ViewMode (ViewDashboard), renderViewWithDimsAndCaps )
import Control.Exception ( SomeException, try )
import Data.Char ( isDigit )
import Data.List ( intercalate, isPrefixOf )
import Data.Maybe ( fromMaybe )
import System.Directory ( doesFileExist )
import System.Environment ( getEnvironment )
import System.Exit
    ( ExitCode(..), exitFailure, exitSuccess, exitWith )
import System.FilePath ( (</>) )
import System.IO ( hIsTerminalDevice, hPutStrLn, stderr, stdin, stdout )
import System.Process
    ( CreateProcess(..),
      StdStream(..),
      createProcess,
      proc,
      readCreateProcessWithExitCode,
      readProcessWithExitCode,
      waitForProcess )
import Text.Read ( readMaybe )
import qualified Data.ByteString as BS ( getContents, readFile )
import qualified Data.ByteString.Char8 as BSC8 ( lines )
import Control.Monad ( when )
import qualified Data.Map.Strict as Map ( toList )
import qualified Data.Text as T ( pack, unpack )
import qualified Data.Text.IO as TIO
    ( hPutStrLn, putStr, putStrLn )

-- | Direct execution entry point for standalone @buildr@ binary.
runBuildrCli :: [String] -> IO ()
runBuildrCli args =
  executeInvocation False (partitionCliArgs False args)

-- | Direct execution entry point for native Cabal external command @cabal-buildr@.
runCabalBuildrCli :: [String] -> IO ()
runCabalBuildrCli args =
  executeInvocation True (partitionCliArgs True args)

-- | Executes a parsed invocation according to CLI dispatch rules (§18).
executeInvocation :: Bool -> CliInvocation -> IO ()
executeInvocation isPlugin = \case
  InvokeCabalQuery qtype cabalArgs ->
    executeCabalQuery qtype cabalArgs
  InvokeCommand cmd ->
    runCommand cmd
  InvokeHelp maybeTopic -> do
    putStrLn (formatCliHelp isPlugin maybeTopic)
    exitSuccess
  InvokeVersion -> do
    putStrLn formatCliVersion
    exitSuccess
  InvokeFailure errText -> do
    TIO.hPutStrLn stderr errText
    exitWith (ExitFailure 2)

-- | Executes informational and query operations directly through Cabal (§18).
executeCabalQuery :: CabalQueryType -> [String] -> IO ()
executeCabalQuery qtype args = do
  let cabalArgs = case qtype of
        QueryNumericVersion -> ["--numeric-version"]
        _                   -> "build" : args
      cabalProc = (proc "cabal" cabalArgs)
        { std_in  = Inherit
        , std_out = Inherit
        , std_err = Inherit
        }
  (_, _, _, ph) <- createProcess cabalProc
  code <- waitForProcess ph
  exitWith code

-- | Executes the selected CLI command.
runCommand :: Command -> IO ()
runCommand = \case
  CmdDoctor -> runDoctor
  CmdReplay opts -> runReplay opts
  CmdBuild cliOpts -> do
    let cliConfig = BuildConfig
          { cfgViewMode     = cboViewMode cliOpts
          , cfgErrorStyle   = cboErrorStyle cliOpts
          , cfgKeepGoing    = cboKeepGoing cliOpts
          , cfgExplainHoles = cboExplainHoles cliOpts
          , cfgThemeName    = cboThemeName cliOpts
          }
    res <- resolveEffectiveConfig cliConfig
    case res of
      Left err -> do
        TIO.hPutStrLn stderr (describeConfigError err)
        exitWith (ExitFailure 2)
      Right resolved -> do
        let opts = BuildOpts
              { boViewMode     = resViewMode resolved
              , boErrorStyle   = resErrorStyle resolved
              , boKeepGoing    = resKeepGoing resolved
              , boExplainHoles = resExplainHoles resolved
              , boJsonSink     = cboJsonSink cliOpts
              , boRecordFile   = cboRecordFile cliOpts
              , boThemeName    = resThemeName resolved
              , boTargets      = cboTargets cliOpts
              , boCabalArgs    = cboCabalArgs cliOpts
              , boSummary      = cboSummary cliOpts
              }
        buildRes <- runBuild opts
        exitWith (runBuildResultToExitCode buildRes)
  CmdWatch (WatchOpts targets) -> runWatch targets
  CmdWhy (WhyOpts modName maybeUnit) -> runWhy modName maybeUnit
  CmdStats (StatsOpts maybeDir) -> runStats maybeDir
  CmdTheme (ThemeOpts subargs) -> runTheme subargs

-- | Environment diagnostic and compatibility validator per §7, §8.3, §15, §18, and §19.
runDoctor :: IO ()
runDoctor = do
  putStrLn "buildr doctor: running environment health check..."
  resCabal <- try (readProcessWithExitCode "cabal" ["--numeric-version"] "") :: IO (Either SomeException (ExitCode, String, String))
  resGhc <- try (readProcessWithExitCode "ghc" ["--numeric-version"] "") :: IO (Either SomeException (ExitCode, String, String))
  let cabalVer = case resCabal of
        Right (ExitSuccess, out, _) -> safeFirstLine out
        _                           -> "not found"
      ghcVer = case resGhc of
        Right (ExitSuccess, out, _) -> safeFirstLine out
        _                           -> "not found"
  putStrLn ("  cabal-install: " <> cabalVer)
  putStrLn ("  GHC:           " <> ghcVer)

  -- Check Cabal version compatibility for native external commands (§18)
  let cabalMajor = parseMajorVersion cabalVer
  if cabalMajor >= 3
    then putStrLn "  Cabal support: >= 3.0 (native external command discovery supported)"
    else putStrLn "  Cabal support: < 3.0 (cabal external commands require Cabal 3.0+)"

  -- Check cabal-buildr discovery on PATH or companion directory (§18)
  cabalBuildrCandidate <- resolveCompanionBinary "cabal-buildr"
  cabalBuildrExists <- doesFileExist cabalBuildrCandidate
  if cabalBuildrExists
    then putStrLn ("  cabal-buildr:  available at " <> cabalBuildrCandidate <> " ('cabal buildr' ready)")
    else putStrLn "  cabal-buildr:  not found on PATH (run 'cabal install' to enable 'cabal buildr')"

  -- Check buildr-ghc transparent compiler wrapper on PATH or companion directory (§8.1)
  wrapperPath <- resolveCompanionBinary "buildr-ghc"
  wrapperExists <- doesFileExist wrapperPath
  if wrapperExists
    then putStrLn ("  buildr-ghc:    available at " <> wrapperPath <> " (compiler wrapper ready)")
    else putStrLn "  buildr-ghc:    not found on PATH (run 'cabal install' or put buildr-ghc on PATH)"

  -- Check IPC transport abstraction (§7, §23, §24)
  let sampleIpcPath = resolveIpcPath "health-check"
      ipcTransport = detectIpcTransport sampleIpcPath
      ipcDesc = case ipcTransport of
        TransportWindowsNamedPipe -> "Windows Named Pipe per session (\\\\.\\pipe\\buildr-<session>; untested on Windows)"
        TransportUnixSocket       -> "Unix domain socket per session, in a private (0700) per-user directory"
  putStrLn ("  IPC transport: " <> ipcDesc)

  -- Check Terminal Dimensions and VT Sequence Capabilities (§7, §17, §19)
  dims <- getTerminalDimensions
  caps <- detectTerminalCaps
  putStrLn ("  Terminal size: " <> show (tdCols dims) <> " cols x " <> show (tdRows dims) <> " rows")
  let colorDesc = case tcColorDepth caps of
        DepthTrueColor24 -> "24-bit TrueColor"
        DepthPalette256  -> "ANSI 256 color (automatic downgrade)"
        DepthAnsi16      -> "ANSI 16 color (high-intensity)"
        DepthMonochrome  -> "monochrome (NO_COLOR set)"
  putStrLn ("  Color support: " <> colorDesc)
  let vtFeatures = filter (not . null)
        [ if tcOsc8Hyperlinks caps then "OSC 8 Hyperlinks" else ""
        , if tcOsc9Progress caps then "OSC 9;4 Taskbar Progress" else ""
        , if tcUndercurl caps then "SGR 4:3 Undercurl" else ""
        ]
      vtDesc = if null vtFeatures then "standard ANSI escapes" else intercalate ", " vtFeatures
  putStrLn ("  VT features:   " <> vtDesc)

  -- §15 hinsight exact version gate verification
  gate <- checkHinsightGate (T.pack ghcVer)
  TIO.putStrLn ("  hinsight:      " <> formatGateNote gate)
  putStrLn "Environment is ready for buildr."
  where
    parseMajorVersion str =
      let digits = takeWhile isDigit str
      in fromMaybe 0 (readMaybe digits :: Maybe Int)

-- | Replays a recorded Event Protocol v1 JSON log file using resolved theme and terminal capabilities.
runReplay :: ReplayOpts -> IO ()
runReplay (ReplayOpts filePath viewMode cliTheme speed startPaused finalOnly) = do
  content <- if filePath == "-" then BS.getContents else BS.readFile filePath
  let rawLines = BSC8.lines content
      vr = validateEventLines rawLines
      events = svrAcceptedEvents vr
  -- no silent loss: report malformed lines, unknown kinds, and protocol anomalies (audit F-18)
  mapM_ (\a -> TIO.hPutStrLn stderr ("buildr replay: " <> a)) (take 10 (svrAnomalies vr))
  when (length (svrAnomalies vr) > 10) $
    hPutStrLn stderr ("buildr replay: ... and " <> show (length (svrAnomalies vr) - 10) <> " more protocol anomaly(ies)")
  case svrFinality vr of
    StreamIncomplete msg -> hPutStrLn stderr ("buildr replay: trace incomplete (" <> T.unpack msg <> ")")
    StreamComplete       -> pure ()
  if null events && not (null rawLines)
    then do
      TIO.putStrLn "Warning: no valid Event Protocol v1 events decoded from log."
      exitFailure
    else do
      let partialConfig = BuildConfig
            { cfgViewMode     = Just viewMode
            , cfgErrorStyle   = Nothing
            , cfgKeepGoing    = Nothing
            , cfgExplainHoles = Nothing
            , cfgThemeName    = cliTheme
            }
      resConfig <- resolveEffectiveConfig partialConfig
      theme <- case resConfig of
        Right resolved -> case resThemeName resolved of
          Just t  -> pure (fromMaybe rasikaTheme (getThemeByName (T.pack t)))
          Nothing -> pure rasikaTheme
        Left _ -> pure rasikaTheme

      dims <- getTerminalDimensions
      caps <- detectTerminalCaps
      outTty <- hIsTerminalDevice stdout
      inTty <- hIsTerminalDevice stdin
      if finalOnly || not outTty || not inTty
        then do
          let finalModel = foldEvents initialModel events
              effMode = effectiveViewMode viewMode dims
          if effMode == ViewDashboard
            then do
              let opts = dashboardOptionsFromEvents events
                  finality = case svrFinality vr of
                    StreamIncomplete _ -> FinalInterrupted
                    StreamComplete     -> bmFinality finalModel
              TIO.putStr (renderDashboard caps theme dims opts finality finalModel)
            else TIO.putStr (renderViewWithDimsAndCaps caps theme dims effMode Nothing finalModel)
        else runTimedReplay caps theme viewMode speed startPaused events
      exitSuccess

-- | Why mode showing rebuild reasons and interface diffs (§14, §18).
runWhy :: String -> Maybe String -> IO ()
runWhy modName maybeUnit = do
  putStrLn "================================================================================"
  putStrLn ("=== buildr why: Inspecting Rebuild Reasons for " <> modName <> " ===")
  putStrLn "================================================================================"
  curEnv <- getEnvironment
  let whyEnv = ("BUILDR_WHY", "1") : curEnv
      unitArgs = maybe [] (\u -> [u]) maybeUnit
      cabalArgs = ["build", "--ghc-options=-ddump-hi-diffs"] <> unitArgs
      cabalProc = (proc "cabal" cabalArgs) { env = Just whyEnv }
  (exitCode, stdoutStr, stderrStr) <- readCreateProcessWithExitCode cabalProc ""
  let fullOutput = T.pack (stdoutStr <> "\n" <> stderrStr)
      diffs = parseHiDiffs fullOutput
  TIO.putStr (formatRebuildDiff (T.pack modName) diffs)
  putStrLn "================================================================================"
  exitWith exitCode

-- | Stats mode displaying estimate accuracy and timing statistics (§10.3, §18).
runStats :: Maybe FilePath -> IO ()
runStats maybeDir = do
  histPath <- case maybeDir of
    Just d  -> pure (d </> "history.json")
    Nothing -> defaultHistoryPath
  cache <- loadHistoryCache histPath
  let entries = Map.toList (hcEntries cache)
  putStrLn "================================================================================"
  putStrLn "=== buildr: Compilation Timing & Estimate Accuracy Statistics ==="
  putStrLn "================================================================================"
  putStrLn ("History file: " <> histPath)
  putStrLn ("Total recorded modules: " <> show (length entries))
  putStrLn "\n--- Top Slowest Modules (by median compile time) ---"
  let slowest = take 5 (getSlowestModules cache)
  if null slowest
    then putStrLn "  No module timings recorded yet."
    else mapM_ (\(k, dur) -> putStrLn ("  " <> T.unpack (hkModule k) <> ": " <> show dur <> " ms")) slowest
  putStrLn "\n--- Top Heaviest Modules (by peak allocation) ---"
  let heaviest = take 5 (getHeaviestModules cache)
  if null heaviest
    then putStrLn "  No module allocations recorded yet."
    else mapM_ (\(k, bytes) -> putStrLn ("  " <> T.unpack (hkModule k) <> ": " <> show (bytes `div` 1048576) <> " MB")) heaviest

  putStrLn "\n--- Estimate Quality & Accuracy Metrics (§5 B6, §10.3) ---"
  let mMae = computeMedianAbsoluteError cache
      mMape = computeMedianAbsolutePercentageError cache
      overruns = countHistoricalOverruns cache
  case (mMae, mMape) of
    (Just mae, Just mape) -> do
      let maeVal = (fromIntegral (round (mae * 10.0) :: Int) / 10.0) :: Double
          mapeVal = (fromIntegral (round (mape * 10.0) :: Int) / 10.0) :: Double
      putStrLn ("  Median Absolute Error (MAE):       " <> show maeVal <> " ms")
      putStrLn ("  Median Absolute Pct Error (MAPE):   " <> show mapeVal <> "%")
      let b6Status = if mapeVal < 20.0
                       then "PASS (< 20.0% error target)"
                       else "FAIL (>= 20.0% error target)"
      putStrLn ("  Benchmark Criterion B6 Status:      " <> b6Status)
    _ -> putStrLn "  Estimate Accuracy (MAE / MAPE):    Insufficient historical samples (requires >= 2 runs per module)"
  putStrLn ("  Historical Overruns (> 1.5x usual): " <> show overruns <> " occurrences recorded")
  putStrLn "================================================================================"

-- | Theme management subcommand router (§17, §18).
runTheme :: [String] -> IO ()
runTheme = \case
  [] -> do
    putStrLn "Available themes: "
    mapM_ (TIO.putStrLn . ("  * " <>) . themeName) builtinThemes
  ("list":_) -> do
    putStrLn "Available themes: "
    mapM_ (TIO.putStrLn . ("  * " <>) . themeName) builtinThemes
  ("preview":name:_) -> do
    isFile <- doesFileExist name
    if isFile
      then do
        content <- readUtf8File name
        case parseThemeToml content of
          Left err -> putStrLn ("Failed to parse theme TOML file '" <> name <> "': " <> T.unpack err)
          Right t  -> TIO.putStr (previewTheme t)
      else case getThemeByName (T.pack name) of
        Just t  -> TIO.putStr (previewTheme t)
        Nothing -> putStrLn ("Unknown theme or file not found: " <> name)
  ("preview":[]) ->
    TIO.putStr (previewTheme rasikaTheme)
  ("check":name:_) -> do
    isFile <- doesFileExist name
    if isFile
      then do
        content <- readUtf8File name
        case parseThemeToml content of
          Left err -> putStrLn ("Failed to parse theme TOML file '" <> name <> "': " <> T.unpack err)
          Right t -> do
            putStrLn ("Checking contrast ratios for theme file '" <> name <> "' against WCAG 2.1 (minimum 4.5:1):")
            let results = checkThemeContrast t
            mapM_ (\(role, ratio, pass) ->
              let status = if pass then "PASS" else "FAIL"
                  ratioVal = (fromIntegral (round (ratio * 10.0) :: Int) / 10.0) :: Double
                  ratioStr = show ratioVal <> ":1"
              in putStrLn ("  [" <> status <> "] " <> T.unpack role <> ": " <> ratioStr)
              ) results
      else case getThemeByName (T.pack name) of
        Just t -> do
          putStrLn ("Checking contrast ratios for theme '" <> name <> "' against WCAG 2.1 (minimum 4.5:1):")
          let results = checkThemeContrast t
          mapM_ (\(role, ratio, pass) ->
            let status = if pass then "PASS" else "FAIL"
                ratioVal = (fromIntegral (round (ratio * 10.0) :: Int) / 10.0) :: Double
                ratioStr = show ratioVal <> ":1"
            in putStrLn ("  [" <> status <> "] " <> T.unpack role <> ": " <> ratioStr)
            ) results
        Nothing -> putStrLn ("Unknown theme or file not found: " <> name)
  ("check":[]) ->
    runTheme ["check", "rasika"]
  ("use":name:_) ->
    case getThemeByName (T.pack name) of
      Just _ -> do
        let projectConfPath = "buildr.toml"
        exists <- doesFileExist projectConfPath
        if exists
          then do
            content <- T.unpack <$> readUtf8File projectConfPath
            let newLines = filter (not . isPrefixOf "theme =") (lines content)
                updatedContent = unlines (newLines ++ ["theme = \"" <> name <> "\""])
            writeUtf8File projectConfPath (T.pack updatedContent)
          else writeUtf8File projectConfPath (T.pack ("# buildr project configuration\ntheme = \"" <> name <> "\"\n"))
        putStrLn ("Active theme set to: " <> name <> " (persisted to " <> projectConfPath <> ")")
      Nothing -> putStrLn ("Unknown theme: " <> name <> ". Available themes: rasika, solarized-dark, monokai, high-contrast, linear-accessible")
  (other:_) ->
    putStrLn ("Unknown theme command: " <> other <> ". Use 'list', 'preview', 'check', or 'use'.")
