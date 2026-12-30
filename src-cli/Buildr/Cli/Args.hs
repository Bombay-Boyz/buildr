-- |
-- Module      : Buildr.Cli.Args
-- Description : Pure CLI argument model and optparse-applicative parser ().
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Option/command types, @optparse-applicative@ parsers with Cabal passthrough
-- partitioning, job-slot parsing, and generated help/version text.
module Buildr.Cli.Args
  ( buildrVersionString
  , CabalQueryType (..)
  , BuildOpts (..)
  , CliBuildOpts (..)
  , defaultCliBuildOpts
  , WatchOpts (..)
  , TestOpts (..)
  , WhyOpts (..)
  , ReplayOpts (..)
  , TimelineOpts (..)
  , StatsOpts (..)
  , ThemeOpts (..)
  , Command (..)
  , CliInvocation (..)
  , buildrParserInfo
  , isCabalQueryArg
  , parseJobSlots
  , extractCompilerOverride
  , validateTraceTargets
  , partitionCliArgs
  , formatCliHelp
  , formatCliVersion
  , safeFirstLine
  ) where

import Buildr.Error (ConfigError (ConfigDuplicateTraceSink), describeConfigError)
import Buildr.Event (ErrorStyle (..))
import Buildr.Grammar (ViewMode (..), allViewModes, parseViewModeText, viewModeName)
import Control.Applicative (many, optional, (<|>))
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as T (intercalate, pack, unpack)
import Data.Version (showVersion)
import Options.Applicative
  ( CommandFields
  , Mod
  , Parser
  , ParserInfo
  , ParserResult (..)
  , ReadM
  , auto
  , command
  , eitherReader
  , execParserPure
  , flag'
  , fullDesc
  , header
  , help
  , helper
  , hsubparser
  , info
  , long
  , metavar
  , noBacktrack
  , option
  , prefs
  , progDesc
  , renderFailure
  , short
  , showHelpOnError
  , strArgument
  , strOption
  , switch
  , value
  , (<**>)
  )
import Paths_buildr (version)
import System.FilePath (normalise)
import Text.Read (readMaybe)

-- | Current buildr library release version string (sourced from @buildr.cabal@).
buildrVersionString :: String
buildrVersionString = showVersion version

-- | Known Cabal query and informational flags passed directly through to Cabal.
data CabalQueryType
  = -- | --dry-run
    QueryDryRun
  | -- | --numeric-version
    QueryNumericVersion
  | -- | --list-sources
    QueryListSources
  | -- | --only-configure
    QueryOnlyConfigure
  | -- | --only-download
    QueryOnlyDownload
  deriving stock (Eq, Show)

-- | Fully resolved build execution options.
data BuildOpts = BuildOpts
  { boViewMode :: !ViewMode
  , boErrorStyle :: !ErrorStyle
  , boKeepGoing :: !Bool
  , boExplainHoles :: !Bool
  , boJsonSink :: !(Maybe FilePath)
  , boRecordFile :: !(Maybe FilePath)
  , boSarifFile :: !(Maybe FilePath)
  , boChromeTraceFile :: !(Maybe FilePath)
  , boThemeName :: !(Maybe String)
  , boTargets :: ![String]
  , boCabalArgs :: ![String]
  , boSummary :: !Bool
  -- ^ always print the full summary, even for a no-op build
  , boNoWait :: !Bool
  -- ^ exit immediately on build completion instead of keeping the interactive view open
  }
  deriving stock (Eq, Show)

-- | Raw CLI-specified build options prior to configuration resolution.
data CliBuildOpts = CliBuildOpts
  { cboViewMode :: !(Maybe ViewMode)
  , cboErrorStyle :: !(Maybe ErrorStyle)
  , cboKeepGoing :: !(Maybe Bool)
  , cboExplainHoles :: !(Maybe Bool)
  , cboJsonSink :: !(Maybe FilePath)
  , cboRecordFile :: !(Maybe FilePath)
  , cboSarifFile :: !(Maybe FilePath)
  , cboChromeTraceFile :: !(Maybe FilePath)
  , cboThemeName :: !(Maybe String)
  , cboTargets :: ![String]
  , cboCabalArgs :: ![String]
  , cboSummary :: !Bool
  , cboNoWait :: !Bool
  }
  deriving stock (Eq, Show)

-- | Default empty CLI build options.
defaultCliBuildOpts :: CliBuildOpts
defaultCliBuildOpts =
  CliBuildOpts
    { cboViewMode = Nothing
    , cboErrorStyle = Nothing
    , cboKeepGoing = Nothing
    , cboExplainHoles = Nothing
    , cboJsonSink = Nothing
    , cboRecordFile = Nothing
    , cboSarifFile = Nothing
    , cboChromeTraceFile = Nothing
    , cboThemeName = Nothing
    , cboTargets = []
    , cboCabalArgs = []
    , cboSummary = False
    , cboNoWait = False
    }

newtype WatchOpts = WatchOpts [String] deriving stock (Eq, Show)
data WhyOpts = WhyOpts !String !(Maybe String) deriving stock (Eq, Show)

-- | @replay FILE [--view V] [--theme T] [--speed N] [--paused] [--final]@.
data ReplayOpts = ReplayOpts
  { roFile :: !FilePath
  , roView :: !ViewMode
  , roLanes :: !Bool
  -- ^ render slot-by-time timeline (@--view lanes@)
  , roTheme :: !(Maybe String)
  , roSpeed :: !Double
  -- ^ trace seconds per wall second (default 1)
  , roPaused :: !Bool
  -- ^ start paused, for stepping
  , roFinal :: !Bool
  -- ^ print only the final state (the pre-2026-11 behaviour)
  , roSarifFile :: !(Maybe FilePath)
  , roChromeTraceFile :: !(Maybe FilePath)
  }
  deriving stock (Eq, Show)

data TimelineOpts = TimelineOpts
  { toFile :: !FilePath
  , toWidth :: !(Maybe Int)
  , toTheme :: !(Maybe String)
  }
  deriving stock (Eq, Show)

data TestOpts = TestOpts
  { testTheme :: !(Maybe String)
  , testCabalArgs :: ![String]
  }
  deriving stock (Eq, Show)

newtype StatsOpts = StatsOpts (Maybe FilePath) deriving stock (Eq, Show)
newtype ThemeOpts = ThemeOpts [String] deriving stock (Eq, Show)

-- | Top-level CLI command representation.
data Command
  = CmdBuild !CliBuildOpts
  | CmdTest !TestOpts
  | CmdWatch !WatchOpts
  | CmdWhy !WhyOpts
  | CmdReplay !ReplayOpts
  | CmdTimeline !TimelineOpts
  | CmdStats !StatsOpts
  | CmdTheme !ThemeOpts
  | CmdDoctor
  | CmdCompletions !String
  deriving stock (Eq, Show)

-- | Parsed outcome of interpreting command-line arguments.
data CliInvocation
  = InvokeCabalQuery !CabalQueryType ![String]
  | InvokeCommand !Command
  | InvokeHelp !(Maybe String)
  | InvokeVersion
  | InvokeFailure !Text
  deriving stock (Eq, Show)

-- | Identifies whether an argument corresponds to a Cabal query or informational request.
isCabalQueryArg :: String -> Maybe CabalQueryType
isCabalQueryArg = \case
  "--dry-run" -> Just QueryDryRun
  "--numeric-version" -> Just QueryNumericVersion
  "--list-sources" -> Just QueryListSources
  "--only-configure" -> Just QueryOnlyConfigure
  "--only-download" -> Just QueryOnlyDownload
  _ -> Nothing

-- | Parses requested concurrency slot limits from Cabal options or command-line arguments.
parseJobSlots :: [String] -> Maybe Int
parseJobSlots = \case
  [] -> Nothing
  ("-j" : val : rest)
    | Just n <- readMaybe val, n > 0 -> Just n
    | otherwise -> parseJobSlots rest
  ("--jobs" : val : rest)
    | Just n <- readMaybe val, n > 0 -> Just n
    | otherwise -> parseJobSlots rest
  ("-jsem" : _sem : rest) ->
    case parseJobSlots rest of
      Just n -> Just n
      Nothing -> Just 8
  (tok : rest)
    | "-j" `isPrefixOf` tok && length tok > 2
    , Just n <- readMaybe (drop 2 tok)
    , n > 0 ->
        Just n
    | "--jobs=" `isPrefixOf` tok
    , Just n <- readMaybe (drop 7 tok)
    , n > 0 ->
        Just n
    | otherwise -> parseJobSlots rest

-- ---------------------------------------------------------------------------
-- optparse-applicative parsers (also usable for shell completions & --help)

viewModeReader :: ReadM ViewMode
viewModeReader = eitherReader (either (Left . T.unpack) Right . parseViewModeText . T.pack)

errorStyleReader :: ReadM ErrorStyle
errorStyleReader = eitherReader $ \case
  "classic" -> Right ErrorClassic
  "friendly" -> Right ErrorFriendly
  other -> Left ("Unknown error style: '" <> other <> "'. Expected one of: classic, friendly.")

buildOptsParser :: Parser CliBuildOpts
buildOptsParser =
  ( \vm es kg eh js rf sf ct th noCol tg ca su nw ->
      CliBuildOpts vm es kg eh js rf sf ct (if noCol then Just "plain" else th) tg ca su nw
  )
    <$> optional (option viewModeReader (long "view" <> metavar "VIEW" <> help ("Deprecated (unified view is now default): " <> viewList)))
    <*> optional (option errorStyleReader (long "errors" <> metavar "STYLE" <> help "Select diagnostic layout: classic, friendly"))
    <*> optional
      ( flag' True (long "keep-going" <> short 'k' <> help "Continue compiling unaffected modules after an error")
          <|> flag' False (long "no-keep-going" <> help "Halt compilation immediately on first error")
      )
    <*> optional
      ( flag' True (long "explain-holes" <> help "Automatically parse and explain typed-hole candidates")
          <|> flag' False (long "no-explain-holes" <> help "Disable typed-hole explanations")
      )
    <*> optional (strOption (long "json" <> metavar "FILE|-" <> help "Stream Event Protocol v1 JSON to a file or stdout"))
    <*> optional (strOption (long "record" <> metavar "FILE.jsonl" <> help "Record deterministic event trace for later replay"))
    <*> optional (strOption (long "sarif" <> metavar "FILE.sarif" <> help "Write SARIF 2.1.0 diagnostics report"))
    <*> optional (strOption (long "chrome-trace" <> metavar "FILE.json" <> help "Write Chrome Trace / Perfetto timeline JSON"))
    <*> optional (strOption (long "theme" <> metavar "NAME|FILE" <> help "Select colour theme (default dark: rasika; also rasika-light, plain, or a .toml file)"))
    <*> switch (long "no-color" <> help "Render in black and white (monochrome)")
    <*> many (strArgument (metavar "TARGETS..."))
    <*> many (strOption (long "cabal-arg" <> metavar "ARG" <> help "Forward an explicit argument to Cabal"))
    <*> switch (long "summary" <> help "Always print the full summary (a no-op build prints one line)")
    <*> switch (long "no-wait" <> help "Exit immediately when the build finishes instead of keeping the interactive view open")
 where
  viewList = T.unpack (T.intercalate ", " (map viewModeName allViewModes))

replayViewReader :: ReadM (ViewMode, Bool)
replayViewReader = eitherReader $ \raw ->
  case T.unpack (T.pack raw) of
    "lanes" -> Right (ViewDashboard, True)
    _ -> either (Left . T.unpack) (\vm -> Right (vm, False)) (parseViewModeText (T.pack raw))

replayOptsParser :: Parser ReplayOpts
replayOptsParser =
  (\f (vm, lanes) th noCol sp pa fi sr ct -> ReplayOpts f vm lanes (if noCol then Just "plain" else th) sp pa fi sr ct)
    <$> strArgument (metavar "FILE.jsonl")
    <*> option replayViewReader (long "view" <> metavar "VIEW" <> value (ViewDashboard, False) <> help "Select view (default: dashboard; also supports: lanes)")
    <*> optional (strOption (long "theme" <> metavar "NAME|FILE" <> help "Select colour theme (default dark: rasika; also rasika-light, plain, or a .toml file)"))
    <*> switch (long "no-color" <> help "Render in black and white (monochrome)")
    <*> option auto (long "speed" <> metavar "N" <> value 1.0 <> help "Trace seconds per wall second (default: 1)")
    <*> switch (long "paused" <> help "Start paused for stepping")
    <*> switch (long "final" <> help "Print only the final state")
    <*> optional (strOption (long "sarif" <> metavar "FILE.sarif" <> help "Write SARIF 2.1.0 diagnostics report"))
    <*> optional (strOption (long "chrome-trace" <> metavar "FILE.json" <> help "Write Chrome Trace / Perfetto timeline JSON"))

timelineOptsParser :: Parser TimelineOpts
timelineOptsParser =
  (\f w th noCol -> TimelineOpts f w (if noCol then Just "plain" else th))
    <$> strArgument (metavar "FILE.jsonl")
    <*> optional (option auto (long "width" <> metavar "COLS" <> help "Timeline width in columns (default: terminal width)"))
    <*> optional (strOption (long "theme" <> metavar "NAME|FILE" <> help "Select colour theme (default dark: rasika; also rasika-light, plain, or a .toml file)"))
    <*> switch (long "no-color" <> help "Render in black and white (monochrome)")

whyOptsParser :: Parser WhyOpts
whyOptsParser =
  WhyOpts
    <$> strArgument (metavar "MODULE")
    <*> optional (strOption (long "unit" <> metavar "UNIT" <> help "Restrict lookup to a specific unit"))

statsOptsParser :: Parser StatsOpts
statsOptsParser =
  StatsOpts <$> optional (strOption (long "project" <> metavar "DIR" <> help "Project directory"))

commandParser :: Parser Command
commandParser = hsubparser subcmds
 where
  subcmds :: Mod CommandFields Command
  subcmds =
    mconcat
      [ command "build" (info ((CmdBuild <$> buildOptsParser) <**> helper) (progDesc "Compile Haskell targets with live rendering"))
      , command "test" (info ((CmdTest . parseTestOpts <$> many (strArgument (metavar "ARGS..."))) <**> helper) (progDesc "Run cabal test suites with buildr theme styling"))
      , command "watch" (info ((CmdWatch . WatchOpts <$> many (strArgument (metavar "ARGS..."))) <**> helper) (progDesc "Continuous rebuild on file modification (zen view by default)"))
      , command "why" (info ((CmdWhy <$> whyOptsParser) <**> helper) (progDesc "Explain rebuild reasons and inspect interface diffs"))
      , command "replay" (info ((CmdReplay <$> replayOptsParser) <**> helper) (progDesc "Replay a recorded Event Protocol v1 JSON log trace"))
      , command "timeline" (info ((CmdTimeline <$> timelineOptsParser) <**> helper) (progDesc "Render a slot-by-time lane timeline from a recorded trace"))
      , command "stats" (info ((CmdStats <$> statsOptsParser) <**> helper) (progDesc "Display estimate accuracy, slowest and heaviest module metrics"))
      , command "theme" (info ((CmdTheme . ThemeOpts <$> many (strArgument (metavar "ARGS..."))) <**> helper) (progDesc "Manage, preview, and verify WCAG 2.1 contrast for terminal themes"))
      , command "doctor" (info (pure CmdDoctor <**> helper) (progDesc "Verify environment, compiler, terminal features, and hinsight gate"))
      , command "completions" (info ((CmdCompletions <$> strArgument (metavar "bash|zsh|fish")) <**> helper) (progDesc "Print shell completion script"))
      ]

-- | Top-level 'ParserInfo' for generated @--help@, shell completions, and man pages.
buildrParserInfo :: Bool -> ParserInfo Command
buildrParserInfo isPlugin =
  info
    (commandParser <**> helper)
    ( fullDesc
        <> header
          ( "buildr v"
              <> buildrVersionString
              <> " — compilation renderer and build front-end for Haskell"
              <> (if isPlugin then " (cabal external command mode)" else "")
          )
    )

-- | Standard Cabal flags that consume the immediately following token (D13 / R-H06).
cabalValueFlags :: [String]
cabalValueFlags =
  [ "-w"
  , "--with-compiler"
  , "--with-ghc"
  , "--with-ghc-pkg"
  , "--with-hc-pkg"
  , "--with-gcc"
  , "--with-hsc2hs"
  , "--with-alex"
  , "--with-happy"
  , "-j"
  , "--jobs"
  , "-O"
  , "--optimization"
  , "-f"
  , "--flags"
  , "-c"
  , "--constraint"
  , "--preference"
  , "--allow-newer"
  , "--allow-older"
  , "--index-state"
  , "--package-db"
  , "--max-backjumps"
  , "--extra-include-dirs"
  , "--extra-lib-dirs"
  , "--project-file"
  , "--project-dir"
  , "--builddir"
  , "--store-dir"
  , "--logs-dir"
  , "--ghc-option"
  , "--ghc-options"
  ]

-- | Split build tokens into buildr-owned flags/targets and unrecognized Cabal flags
-- while keeping everything after @--@ verbatim as Cabal passthrough args.
splitBuildAndCabal :: [String] -> ([String], [String])
splitBuildAndCabal raw =
  let (beforeDD, afterDD) = break (== "--") raw
      passthroughDD = drop 1 afterDD
      (buildrToks, cabalToks) = go beforeDD [] []
   in (reverse buildrToks, reverse cabalToks <> passthroughDD)
 where
  buildrValueFlags = ["--view", "--errors", "--json", "--record", "--sarif", "--chrome-trace", "--theme", "--cabal-arg"]
  buildrEqPrefixes = ["--view=", "--errors=", "--json=", "--record=", "--sarif=", "--chrome-trace=", "--theme=", "--cabal-arg="]
  buildrSwitchFlags = ["--keep-going", "--no-keep-going", "--explain-holes", "--no-explain-holes", "-k", "--summary", "--no-wait", "--no-color"]
  go [] bAcc cAcc = (bAcc, cAcc)
  go (t : ts) bAcc cAcc
    | t `elem` buildrValueFlags = case ts of
        (v : rest) -> go rest (v : t : bAcc) cAcc
        [] -> go [] (t : bAcc) cAcc
    | any (`isPrefixOf` t) buildrEqPrefixes = go ts (t : bAcc) cAcc
    | t `elem` buildrSwitchFlags = go ts (t : bAcc) cAcc
    | t `elem` cabalValueFlags = case ts of
        (v : rest) -> go rest bAcc (v : t : cAcc)
        [] -> go [] bAcc (t : cAcc)
    | "-" `isPrefixOf` t = go ts bAcc (t : cAcc)
    | otherwise = go ts (t : bAcc) cAcc

-- | Extracts any user-supplied compiler selection (@-w@, @--with-compiler@,
-- @--with-ghc@, attached @-w/path@, last flag wins) while skipping values of
-- other Cabal flags (so @--ghc-options -w@ is never stolen, R-H07).
extractCompilerOverride :: [String] -> (Maybe FilePath, [String])
extractCompilerOverride = go Nothing []
 where
  compilerFlags = ["-w", "--with-compiler", "--with-ghc"]
  eqPrefixes = ["-w=", "--with-compiler=", "--with-ghc="]
  otherValueFlags = filter (`notElem` compilerFlags) cabalValueFlags
  go sel acc [] = (sel, reverse acc)
  go sel acc (t : ts)
    | t `elem` compilerFlags = case ts of
        (v : rest) -> go (Just v) acc rest
        [] -> (sel, reverse (t : acc))
    | Just v <- matchEq t = go (Just v) acc ts
    | "-w" `isPrefixOf` t && length t > 2 = go (Just (drop 2 t)) acc ts
    | t `elem` otherValueFlags = case ts of
        (v : rest) -> go sel (v : t : acc) rest
        [] -> (sel, reverse (t : acc))
    | otherwise = go sel (t : acc) ts
  matchEq tok = foldr (\p rest -> stripPref p tok <|> rest) Nothing eqPrefixes
  stripPref p s = if p `isPrefixOf` s then Just (drop (length p) s) else Nothing

-- | Purely partitions and interprets command-line arguments using @optparse-applicative@.
partitionCliArgs :: Bool -> [String] -> CliInvocation
partitionCliArgs isPlugin args = case args of
  [] ->
    if isPlugin
      then InvokeCommand (CmdBuild defaultCliBuildOpts)
      else InvokeHelp Nothing
  ("--help" : _) -> InvokeHelp Nothing
  ("-h" : _) -> InvokeHelp Nothing
  ("help" : remArgs) -> case remArgs of
    (sub : _) -> InvokeHelp (Just sub)
    [] -> InvokeHelp Nothing
  ("--version" : _) -> InvokeVersion
  ("-V" : _) -> InvokeVersion
  ("-v" : remArgs)
    | null remArgs -> InvokeVersion
    | isPlugin -> parseAsBuild args
    | otherwise -> InvokeVersion
  ("version" : _) -> InvokeVersion
  (firstArg : rest) -> case firstArg of
    "build"
      | "--help" `elem` rest || "-h" `elem` rest -> InvokeHelp (Just "build")
      | otherwise -> parseAsBuild rest
    "test"
      | "--help" `elem` rest || "-h" `elem` rest -> InvokeHelp (Just "test")
      | otherwise -> InvokeCommand (CmdTest (parseTestOpts rest))
    "watch"
      | "--help" `elem` rest || "-h" `elem` rest -> InvokeHelp (Just "watch")
      | otherwise -> InvokeCommand (CmdWatch (WatchOpts rest))
    "theme"
      | "--help" `elem` rest || "-h" `elem` rest -> InvokeHelp (Just "theme")
      | otherwise -> InvokeCommand (CmdTheme (ThemeOpts rest))
    "doctor"
      | "--help" `elem` rest || "-h" `elem` rest -> InvokeHelp (Just "doctor")
      | otherwise -> InvokeCommand CmdDoctor
    "why" -> runSubparser args
    "replay" -> runSubparser args
    "timeline" -> runSubparser args
    "stats" -> runSubparser args
    "completions" -> runSubparser args
    _ -> case findQueryArg args of
      Just qtype -> InvokeCabalQuery qtype args
      Nothing -> parseAsBuild args
 where
  findQueryArg [] = Nothing
  findQueryArg (x : xs)
    | x `elem` cabalValueFlags = findQueryArg (drop 1 xs)
    | otherwise = isCabalQueryArg x <|> findQueryArg xs

  pPrefs = prefs (showHelpOnError <> noBacktrack)

  runSubparser toks =
    case execParserPure pPrefs (buildrParserInfo isPlugin) toks of
      Success cmd -> InvokeCommand cmd
      Failure failure ->
        let (msg, _) = renderFailure failure (if isPlugin then "cabal buildr" else "buildr")
         in InvokeFailure (T.pack msg)
      CompletionInvoked _ -> InvokeHelp Nothing

  parseAsBuild rawTokens =
    let (buildrToks, cabalToks) = splitBuildAndCabal rawTokens
        pInfo = info buildOptsParser fullDesc
     in case execParserPure pPrefs pInfo buildrToks of
          Success opts ->
            let merged = opts{cboCabalArgs = cboCabalArgs opts <> cabalToks}
             in case validateTraceTargets (cboRecordFile merged) (cboJsonSink merged) of
                  Left cfgErr -> InvokeFailure (describeConfigError cfgErr)
                  Right () -> InvokeCommand (CmdBuild merged)
          Failure failure ->
            let (msg, _) = renderFailure failure (if isPlugin then "cabal buildr" else "buildr build")
             in InvokeFailure (T.pack msg)
          CompletionInvoked _ -> InvokeHelp (Just "build")

parseTestOpts :: [String] -> TestOpts
parseTestOpts = go Nothing []
 where
  go mTh acc [] = TestOpts mTh (reverse acc)
  go _ acc ("--no-color" : xs) = go (Just "plain") acc xs
  go _ acc ("--theme" : t : xs) = go (Just t) acc xs
  go mTh acc (x : xs)
    | Just t <- stripPrefixEq "--theme=" x = go (Just t) acc xs
    | otherwise = go mTh (x : acc) xs
  stripPrefixEq p s =
    if p `isPrefixOf` s then Just (drop (length p) s) else Nothing

-- | Rejects identical @--record@ and @--json@ sink paths (stripping leading @./@).
validateTraceTargets :: Maybe FilePath -> Maybe FilePath -> Either ConfigError ()
validateTraceTargets (Just a) (Just b)
  | cleanPath a == cleanPath b = Left (ConfigDuplicateTraceSink a b)
 where
  cleanPath p =
    let n = normalise p
     in case n of
          ('.' : '/' : rest) -> rest
          _ -> n
validateTraceTargets _ _ = Right ()

-- | Formats CLI help generated by @optparse-applicative@ for top-level or subcommand topics.
formatCliHelp :: Bool -> Maybe String -> String
formatCliHelp isPlugin maybeTopic =
  let progName = if isPlugin then "cabal buildr" else "buildr"
      toks = case maybeTopic of
        Just sub | sub `elem` ["build", "watch", "why", "replay", "timeline", "stats", "theme", "doctor", "completions"] -> [sub, "--help"]
        _ -> ["--help"]
   in case execParserPure (prefs mempty) (buildrParserInfo isPlugin) toks of
        Failure failure -> fst (renderFailure failure progName)
        _ -> "buildr v" <> buildrVersionString

-- | Formats version identification for buildr.
formatCliVersion :: String
formatCliVersion = "buildr v" <> buildrVersionString

-- | Safe extraction of the first line from a multiline string without partial functions.
safeFirstLine :: String -> String
safeFirstLine s = case lines s of
  (l : _) -> l
  [] -> "unknown"
