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
  , DoctorStatus (..)
  , checkCabalVersionRange
  , checkGhcVersionRange
  , updateThemeInToml
  , formatCliHelp
  , formatCliVersion
  ) where

import Buildr.Utf8 (readUtf8File, readUtf8Strict, writeFileAtomic)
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
import Buildr.Error (ConfigError (..), describeConfigError)
import Buildr.Exception (trySync)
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
import Data.Char ( isDigit )
import Data.List ( intercalate )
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
import qualified Data.ByteString.Lazy as BSL ( fromStrict )
import qualified Data.ByteString.Char8 as BSC8 ( lines )
import Control.Monad ( when )
import qualified Data.Map.Strict as Map ( toList )
import Data.Text ( Text )
import qualified Data.Text as T ( breakOn, intercalate, isPrefixOf, isSuffixOf, lines, null, pack, strip, stripStart, unlines, unpack )
import qualified Data.Text.Encoding as TE ( encodeUtf8 )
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

-- | Severity for an individual @buildr doctor@ environment check (audit F-22).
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

-- | Validate Cabal version falls in supported range @3.12@ through @3.16@ (audit F-22).
checkCabalVersionRange :: String -> Either ConfigError Text
checkCabalVersionRange verStr = case parseMajorMinor verStr of
  Just (3, mn) | mn >= 12 && mn <= 16 -> Right (T.pack verStr)
  _ -> Left (ConfigUnsupportedCabalVersion (T.pack verStr))

-- | Validate GHC version is @>= 9.10@ (audit F-22).
checkGhcVersionRange :: String -> Either ConfigError Text
checkGhcVersionRange verStr = case parseMajorMinor verStr of
  Just (maj, mn) | maj > 9 || (maj == 9 && mn >= 10) -> Right (T.pack verStr)
  _ -> Left (ConfigUnsupportedGhcVersion (T.pack verStr))

-- | Updates or inserts top-level @theme = "<name>"@ in a TOML file without
-- appending inside an unrelated @[section]@ (audit F-23).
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
      updated = if null secPart
                  then trimmedTop <> [themeLine]
                  else trimmedTop <> [themeLine, ""] <> secPart
  in T.unlines updated

roundTo1dp :: Double -> Double
roundTo1dp x = fromIntegral (round (x * 10.0) :: Int) / 10.0

-- | Environment diagnostic and compatibility validator per §7, §8.3, §15, §18, and §19.
runDoctor :: IO ()
runDoctor = do
  putStrLn "buildr doctor: running environment health check..."
  resCabal <- trySync (readProcessWithExitCode "cabal" ["--numeric-version"] "")
  resGhc <- trySync (readProcessWithExitCode "ghc" ["--numeric-version"] "")
  let cabalVer = case resCabal of
        Right (ExitSuccess, out, _) -> safeFirstLine out
        _                           -> "not found"
      ghcVer = case resGhc of
        Right (ExitSuccess, out, _) -> safeFirstLine out
        _                           -> "not found"

  let cabalCheck = case resCabal of
        Right (ExitSuccess, _, _) -> case checkCabalVersionRange cabalVer of
          Right _  -> (DocPass, "cabal-install", T.pack cabalVer <> " (supported range: 3.12-3.16)")
          Left err -> (DocBlocker, "cabal-install", describeConfigError err)
        _ -> (DocBlocker, "cabal-install", "not found on PATH (required: 3.12-3.16)")

      ghcCheck = case resGhc of
        Right (ExitSuccess, _, _) -> case checkGhcVersionRange ghcVer of
          Right _  -> (DocPass, "GHC", T.pack ghcVer <> " (supported: >= 9.10)")
          Left err -> (DocBlocker, "GHC", describeConfigError err)
        _ -> (DocBlocker, "GHC", "not found on PATH (required: >= 9.10)")

  -- Check cabal-buildr discovery on PATH or companion directory (§18)
  cabalBuildrCandidate <- resolveCompanionBinary "cabal-buildr"
  cabalBuildrExists <- doesFileExist cabalBuildrCandidate
  let pluginCheck = if cabalBuildrExists
        then (DocPass, "cabal-buildr", T.pack cabalBuildrCandidate <> " ('cabal buildr' ready)")
        else (DocWarning, "cabal-buildr", "not found on PATH (run 'cabal install' to enable 'cabal buildr')")

  -- Check buildr-ghc transparent compiler wrapper on PATH or companion directory (§8.1)
  wrapperPath <- resolveCompanionBinary "buildr-ghc"
  wrapperExists <- doesFileExist wrapperPath
  let wrapperCheck = if wrapperExists
        then (DocPass, "buildr-ghc", T.pack wrapperPath <> " (compiler wrapper ready)")
        else (DocBlocker, "buildr-ghc", "not found on PATH or beside buildr (run 'cabal install' or add buildr-ghc to PATH)")

  let checks = [cabalCheck, ghcCheck, pluginCheck, wrapperCheck]
      statusTag = \case
        DocPass    -> "PASS"
        DocWarning -> "WARN"
        DocBlocker -> "BLOCKER"
  mapM_ (\(st, name, detail) ->
    TIO.putStrLn ("  [" <> statusTag st <> "] " <> name <> ": " <> detail)
    ) checks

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

  let blockers = length [ () | (DocBlocker, _, _) <- checks ]
      warnings = length [ () | (DocWarning, _, _) <- checks ]
  if blockers > 0
    then do
      hPutStrLn stderr ("buildr doctor: " <> show blockers <> " blocker(s), " <> show warnings <> " warning(s).")
      exitFailure
    else if warnings > 0
      then putStrLn ("Environment usable with " <> show warnings <> " warning(s).")
      else putStrLn "Environment is ready for buildr."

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
        Left err -> do
          TIO.hPutStrLn stderr (describeConfigError err)
          exitWith (ExitFailure 2)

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
            else do
              let out = renderViewWithDimsAndCaps caps theme dims effMode Nothing finalModel
              TIO.putStr (if "\n" `T.isSuffixOf` out then out else out <> "\n")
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
      let maeVal = roundTo1dp mae
          mapeVal = roundTo1dp mape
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
          Left err -> do
            TIO.hPutStrLn stderr ("Failed to parse theme TOML file '" <> T.pack name <> "': " <> err)
            exitFailure
          Right t  -> TIO.putStr (previewTheme t)
      else case getThemeByName (T.pack name) of
        Just t  -> TIO.putStr (previewTheme t)
        Nothing -> do
          TIO.hPutStrLn stderr ("Unknown theme or file not found: " <> T.pack name)
          exitFailure
  ("preview":[]) ->
    TIO.putStr (previewTheme rasikaTheme)
  ("check":name:_) -> do
    isFile <- doesFileExist name
    if isFile
      then do
        content <- readUtf8File name
        case parseThemeToml content of
          Left err -> do
            TIO.hPutStrLn stderr ("Failed to parse theme TOML file '" <> T.pack name <> "': " <> err)
            exitFailure
          Right t -> do
            putStrLn ("Checking contrast ratios for theme file '" <> name <> "' against WCAG 2.1 (minimum 4.5:1):")
            let results = checkThemeContrast t
            mapM_ (\(role, ratio, pass) ->
              let status = if pass then "PASS" else "FAIL"
                  ratioVal = roundTo1dp ratio
                  ratioStr = show ratioVal <> ":1"
              in putStrLn ("  [" <> status <> "] " <> T.unpack role <> ": " <> ratioStr)
              ) results
      else case getThemeByName (T.pack name) of
        Just t -> do
          putStrLn ("Checking contrast ratios for theme '" <> name <> "' against WCAG 2.1 (minimum 4.5:1):")
          let results = checkThemeContrast t
          mapM_ (\(role, ratio, pass) ->
            let status = if pass then "PASS" else "FAIL"
                ratioVal = roundTo1dp ratio
                ratioStr = show ratioVal <> ":1"
            in putStrLn ("  [" <> status <> "] " <> T.unpack role <> ": " <> ratioStr)
            ) results
        Nothing -> do
          TIO.hPutStrLn stderr ("Unknown theme or file not found: " <> T.pack name)
          exitFailure
  ("check":[]) ->
    runTheme ["check", "rasika"]
  ("use":name:_) ->
    case getThemeByName (T.pack name) of
      Just _ -> do
        let projectConfPath = "buildr.toml"
        exists <- doesFileExist projectConfPath
        updated <- if exists
          then do
            eContent <- readUtf8Strict projectConfPath
            case eContent of
              Left err -> do
                TIO.hPutStrLn stderr ("Refusing to rewrite non-UTF-8 " <> T.pack projectConfPath <> ": " <> err)
                exitFailure
              Right content -> pure (updateThemeInToml (T.pack name) content)
          else pure ("# buildr project configuration\ntheme = \"" <> T.pack name <> "\"\n")
        writeFileAtomic projectConfPath (BSL.fromStrict (TE.encodeUtf8 updated))
        putStrLn ("Active theme set to: " <> name <> " (persisted to " <> projectConfPath <> ")")
      Nothing -> do
        let accepted = T.intercalate ", " (map themeName builtinThemes)
        TIO.hPutStrLn stderr ("Unknown theme: " <> T.pack name <> ". Available themes: " <> accepted)
        exitFailure
  (other:_) -> do
    hPutStrLn stderr ("Unknown theme command: " <> other <> ". Use 'list', 'preview', 'check', or 'use'.")
    exitFailure
