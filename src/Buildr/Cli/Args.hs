-- |
-- Module      : Buildr.Cli.Args
-- Description : Pure CLI argument model and partitioning.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Option/command types, the pure argument partitioner (§18), job-slot parsing,
-- and help/version text. No IO beyond formatting.
--
-- Split out of "Buildr.Cli" by responsibility (audit R-10).
module Buildr.Cli.Args
  ( buildrVersionString
  , CabalQueryType (..)
  , BuildOpts (..)
  , CliBuildOpts (..)
  , defaultCliBuildOpts
  , WatchOpts (..)
  , WhyOpts (..)
  , ReplayOpts (..)
  , StatsOpts (..)
  , ThemeOpts (..)
  , Command (..)
  , CliInvocation (..)
  , isCabalQueryArg
  , parseJobSlots
  , validateTraceTargets
  , partitionCliArgs
  , formatCliHelp
  , formatCliVersion
  , safeFirstLine
  ) where

import Buildr.Error ( ConfigError(ConfigDuplicateTraceSink), describeConfigError )
import Buildr.Event ( ErrorStyle(..) )
import Buildr.Grammar ( ViewMode(..) )
import Data.List ( isPrefixOf )
import Data.Text ( Text )
import System.FilePath ( normalise )
import Text.Read ( readMaybe )
import qualified Data.ByteString.Char8 as BSC8 ()
import qualified Data.Text as T ( pack )

-- | Current buildr library release version string.
buildrVersionString :: String
buildrVersionString = "0.1.0.0"

-- | Known Cabal query and informational flags passed directly through to Cabal (§18).
data CabalQueryType
  = QueryDryRun          -- ^ --dry-run
  | QueryNumericVersion  -- ^ --numeric-version
  | QueryListSources     -- ^ --list-sources
  | QueryOnlyConfigure   -- ^ --only-configure
  | QueryOnlyDownload    -- ^ --only-download
  deriving (Eq, Show)

-- | Fully resolved build execution options.
data BuildOpts = BuildOpts
  { boViewMode     :: !ViewMode
  , boErrorStyle   :: !ErrorStyle
  , boKeepGoing    :: !Bool
  , boExplainHoles :: !Bool
  , boJsonSink     :: !(Maybe FilePath)
  , boRecordFile   :: !(Maybe FilePath)
  , boThemeName    :: !(Maybe String)
  , boTargets      :: ![String]
  , boCabalArgs    :: ![String]
  , boSummary      :: !Bool   -- ^ always print the full summary, even for a no-op build
  } deriving (Eq, Show)

-- | Raw CLI-specified build options prior to configuration resolution.
data CliBuildOpts = CliBuildOpts
  { cboViewMode     :: !(Maybe ViewMode)
  , cboErrorStyle   :: !(Maybe ErrorStyle)
  , cboKeepGoing    :: !(Maybe Bool)
  , cboExplainHoles :: !(Maybe Bool)
  , cboJsonSink     :: !(Maybe FilePath)
  , cboRecordFile   :: !(Maybe FilePath)
  , cboThemeName    :: !(Maybe String)
  , cboTargets      :: ![String]
  , cboCabalArgs    :: ![String]
  , cboSummary      :: !Bool
  } deriving (Eq, Show)

-- | Default empty CLI build options.
defaultCliBuildOpts :: CliBuildOpts
defaultCliBuildOpts = CliBuildOpts
  { cboViewMode     = Nothing
  , cboErrorStyle   = Nothing
  , cboKeepGoing    = Nothing
  , cboExplainHoles = Nothing
  , cboJsonSink     = Nothing
  , cboRecordFile   = Nothing
  , cboThemeName    = Nothing
  , cboTargets      = []
  , cboCabalArgs    = []
  , cboSummary      = False
  }

newtype WatchOpts = WatchOpts [String] deriving (Eq, Show)
data WhyOpts = WhyOpts !String !(Maybe String) deriving (Eq, Show)
-- | @replay FILE [--view V] [--theme T] [--speed N] [--paused] [--final]@.
data ReplayOpts = ReplayOpts
  { roFile   :: !FilePath
  , roView   :: !ViewMode
  , roTheme  :: !(Maybe String)
  , roSpeed  :: !Double   -- ^ trace seconds per wall second (default 1)
  , roPaused :: !Bool     -- ^ start paused, for stepping
  , roFinal  :: !Bool     -- ^ print only the final state (the pre-2026-11 behaviour)
  } deriving (Eq, Show)
newtype StatsOpts = StatsOpts (Maybe FilePath) deriving (Eq, Show)
newtype ThemeOpts = ThemeOpts [String] deriving (Eq, Show)

-- | Top-level CLI command representation defined in §18.
data Command
  = CmdBuild !CliBuildOpts
  | CmdWatch !WatchOpts
  | CmdWhy !WhyOpts
  | CmdReplay !ReplayOpts
  | CmdStats !StatsOpts
  | CmdTheme !ThemeOpts
  | CmdDoctor
  deriving (Eq, Show)

-- | Parsed outcome of interpreting command-line arguments.
data CliInvocation
  = InvokeCabalQuery !CabalQueryType ![String]
  | InvokeCommand !Command
  | InvokeHelp !(Maybe String)
  | InvokeVersion
  | InvokeFailure !Text
  deriving (Eq, Show)

-- | Identifies whether an argument corresponds to a Cabal query or informational request.
isCabalQueryArg :: String -> Maybe CabalQueryType
isCabalQueryArg = \case
  "--dry-run"          -> Just QueryDryRun
  "--numeric-version"  -> Just QueryNumericVersion
  "--list-sources"     -> Just QueryListSources
  "--only-configure"   -> Just QueryOnlyConfigure
  "--only-download"    -> Just QueryOnlyDownload
  _                    -> Nothing

-- | Parses requested concurrency slot limits from Cabal options or command-line arguments (§14, §18).
-- Recognizes -j<N>, -j <N>, --jobs=<N>, --jobs <N>, and -jsem <semaphore>.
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
      Just n  -> Just n
      Nothing -> Just 8
  (tok : rest)
    | "-j" `isPrefixOf` tok && length tok > 2
    , Just n <- readMaybe (drop 2 tok), n > 0 -> Just n
    | "--jobs=" `isPrefixOf` tok
    , Just n <- readMaybe (drop 7 tok), n > 0 -> Just n
    | otherwise -> parseJobSlots rest

-- | Purely partitions and interprets command-line arguments.
-- When 'isCabalPluginMode' is 'True' (invoked as @cabal-buildr@), arguments without an explicit
-- subcommand default to compilation targeting @cabal build@ per §18.
partitionCliArgs :: Bool -> [String] -> CliInvocation
partitionCliArgs isPlugin args = case args of
  [] ->
    if isPlugin
      then InvokeCommand (CmdBuild defaultCliBuildOpts)
      else InvokeHelp Nothing

  ("--help":_) -> InvokeHelp Nothing
  ("-h":_)     -> InvokeHelp Nothing
  ("help":remArgs) -> case remArgs of
    (sub:_) -> InvokeHelp (Just sub)
    []      -> InvokeHelp Nothing

  ("--version":_) -> InvokeVersion
  ("-v":remArgs)
    | null remArgs -> InvokeVersion
    | isPlugin     -> parseAsBuild args
    | otherwise    -> InvokeVersion
  ("version":_)   -> InvokeVersion

  (firstArg:rest) ->
    case firstArg of
      "build"  -> parseAsBuild rest
      "watch"  -> InvokeCommand (CmdWatch (WatchOpts rest))
      "why"    -> parseAsWhy rest
      "replay" -> parseAsReplay rest
      "stats"  -> parseAsStats rest
      "theme"  -> InvokeCommand (CmdTheme (ThemeOpts rest))
      "doctor" -> InvokeCommand CmdDoctor
      _        ->
        case findQueryArg args of
          Just qtype -> InvokeCabalQuery qtype args
          Nothing    -> parseAsBuild args
  where
    findQueryArg [] = Nothing
    findQueryArg (x:xs) = case isCabalQueryArg x of
      Just qt -> Just qt
      Nothing -> findQueryArg xs

    parseAsWhy = \case
      (m:remA) ->
        let (u, _) = extractUnitOpt remA Nothing []
        in InvokeCommand (CmdWhy (WhyOpts m u))
      [] -> InvokeFailure "Error: 'why' command requires a MODULE name. See 'buildr why --help'."

    extractUnitOpt [] accU accRest = (accU, reverse accRest)
    extractUnitOpt ("--unit":u:xs) _ accRest = extractUnitOpt xs (Just u) accRest
    extractUnitOpt (x:xs) accU accRest = extractUnitOpt xs accU (x:accRest)

    parseAsReplay = \case
      (file:remA) ->
        case extractViewModeE remA ViewGraph of
          Left err -> InvokeFailure err
          Right mode ->
            let mTheme = extractThemeOpt remA Nothing
                speed = case dropWhile (/= "--speed") remA of
                  (_ : v : _) | Just x <- readMaybe v -> x
                  _                                   -> 1
            in InvokeCommand (CmdReplay (ReplayOpts file mode mTheme speed ("--paused" `elem` remA) ("--final" `elem` remA)))
      [] -> InvokeFailure "Error: 'replay' command requires a FILE.jsonl path."

    extractThemeOpt [] acc = acc
    extractThemeOpt ("--theme":t:_) _ = Just t
    extractThemeOpt (arg:xs) acc
      | "--theme=" `isPrefixOf` arg = Just (drop 8 arg)
      | otherwise = extractThemeOpt xs acc

    extractViewModeE [] def = Right def
    extractViewModeE (arg:remA) def
      | arg == "--view" = case remA of
          (v:_) -> parseViewModeE v
          []    -> Left "Missing argument for '--view' flag."
      | "--view=" `isPrefixOf` arg = parseViewModeE (drop 7 arg)
      | otherwise = extractViewModeE remA def

    parseAsStats = \case
      ("--project":d:_) -> InvokeCommand (CmdStats (StatsOpts (Just d)))
      []                -> InvokeCommand (CmdStats (StatsOpts Nothing))
      _                 -> InvokeCommand (CmdStats (StatsOpts Nothing))

    parseAsBuild rawTokens =
      case foldTokens rawTokens defaultCliBuildOpts of
        Left err   -> InvokeFailure err
        Right opts -> case validateTraceTargets (cboRecordFile opts) (cboJsonSink opts) of
          Left cfgErr -> InvokeFailure (describeConfigError cfgErr)
          Right ()    -> InvokeCommand (CmdBuild opts)

    foldTokens [] opts = Right opts
    foldTokens ("--":passthrough) opts =
      Right opts { cboCabalArgs = cboCabalArgs opts <> passthrough }
    foldTokens (tok:remTokens) opts
      | tok == "--view" = case remTokens of
          (v:rest) -> case parseViewModeE v of
            Right vm -> foldTokens rest opts { cboViewMode = Just vm }
            Left err -> Left err
          [] -> Left "Missing argument for '--view' flag."
      | tok == "--errors" = case remTokens of
          (s:rest) -> case parseErrorStyleE s of
            Right es -> foldTokens rest opts { cboErrorStyle = Just es }
            Left err -> Left err
          [] -> Left "Missing argument for '--errors' flag."
      | tok == "--keep-going" = foldTokens remTokens opts { cboKeepGoing = Just True }
      | tok == "--no-keep-going" = foldTokens remTokens opts { cboKeepGoing = Just False }
      | tok == "--explain-holes" = foldTokens remTokens opts { cboExplainHoles = Just True }
      | tok == "--no-explain-holes" = foldTokens remTokens opts { cboExplainHoles = Just False }
      | tok == "--json" = case remTokens of
          (j:rest) -> foldTokens rest opts { cboJsonSink = Just j }
          []       -> Left "Missing argument for '--json' flag."
      | tok == "--record" = case remTokens of
          (r:rest) -> foldTokens rest opts { cboRecordFile = Just r }
          []       -> Left "Missing argument for '--record' flag."
      | tok == "--theme" = case remTokens of
          (t:rest) -> foldTokens rest opts { cboThemeName = Just t }
          []       -> Left "Missing argument for '--theme' flag."
      | tok == "--cabal-arg" = case remTokens of
          (a:rest) -> foldTokens rest opts { cboCabalArgs = cboCabalArgs opts <> [a] }
          []       -> Left "Missing argument for '--cabal-arg' flag."
      | "--view=" `isPrefix` tok =
          case parseViewModeE (drop 7 tok) of
            Right vm -> foldTokens remTokens opts { cboViewMode = Just vm }
            Left err -> Left err
      | "--errors=" `isPrefix` tok =
          case parseErrorStyleE (drop 9 tok) of
            Right es -> foldTokens remTokens opts { cboErrorStyle = Just es }
            Left err -> Left err
      | "--json=" `isPrefix` tok =
          foldTokens remTokens opts { cboJsonSink = Just (drop 7 tok) }
      | "--record=" `isPrefix` tok =
          foldTokens remTokens opts { cboRecordFile = Just (drop 9 tok) }
      | "--theme=" `isPrefix` tok =
          foldTokens remTokens opts { cboThemeName = Just (drop 8 tok) }
      | tok == "-k" = foldTokens remTokens opts { cboKeepGoing = Just True }
      | tok == "--summary" = foldTokens remTokens opts { cboSummary = True }
      | tok `elem` ["--help", "-h"] =
          foldTokens remTokens opts
      | "-" `isPrefix` tok =
          foldTokens remTokens opts { cboCabalArgs = cboCabalArgs opts <> [tok] }
      | otherwise =
          foldTokens remTokens opts { cboTargets = cboTargets opts <> [tok] }

    isPrefix p s = take (length p) s == p

    parseViewModeE = \case
      "graph"     -> Right ViewGraph
      "dashboard" -> Right ViewDashboard
      "zen"       -> Right ViewZen
      "compact"   -> Right ViewZen
      "mosaic"    -> Right ViewMosaic
      "plain"     -> Right ViewPlain
      "linear"    -> Right ViewLinear
      other       -> Left ("Unknown view mode: '" <> T.pack other <> "'. Expected one of: graph, dashboard, zen (alias: compact), mosaic, plain, linear.")

    parseErrorStyleE = \case
      "classic"  -> Right ErrorClassic
      "friendly" -> Right ErrorFriendly
      other      -> Left ("Unknown error style: '" <> T.pack other <> "'. Expected one of: classic, friendly.")

-- | Rejects identical @--record@ and @--json@ sink paths (audit F-02).
validateTraceTargets :: Maybe FilePath -> Maybe FilePath -> Either ConfigError ()
validateTraceTargets (Just a) (Just b)
  | normalise a == normalise b = Left (ConfigDuplicateTraceSink a b)
validateTraceTargets _ _ = Right ()

-- | Formats detailed CLI help for standalone and Cabal external command modes.
formatCliHelp :: Bool -> Maybe String -> String
formatCliHelp isPlugin maybeTopic = case maybeTopic of
  Just "build"  -> "Usage: " <> cmdPrefix <> " build [TARGETS] [--view VIEW] [--errors STYLE] [--keep-going] [--explain-holes] [--json FILE] [--record FILE] [--theme NAME] [--summary] [-- CABAL-ARGS...]\n\n"
               <> "Compile Haskell targets with real-time reactive visualization.\n"
  Just "watch"  -> "Usage: " <> cmdPrefix <> " watch [TARGETS]\n\nRebuild targets automatically on source change (zen view by default).\n"
  Just "why"    -> "Usage: " <> cmdPrefix <> " why MODULE [--unit U]\n\nInspect interface diffs and understand why GHC recompiled a module.\n"
  Just "replay" -> "Usage: " <> cmdPrefix <> " replay FILE.jsonl [--view VIEW] [--speed N] [--paused] [--final]\n\nReplay a recorded Event Protocol v1 build trace at its original timing.\nKeys: space pause, n/p step forward/back, +/- speed, g/G start/end, q quit.\n--final prints only the end state (always used when stdout is not a terminal).\n"
  Just "stats"  -> "Usage: " <> cmdPrefix <> " stats [--project DIR]\n\nDisplay estimation accuracy, timings, and slowest/heaviest modules.\n"
  Just "theme"  -> "Usage: " <> cmdPrefix <> " theme [list|preview|check|use]\n\nInspect, preview, and test terminal themes.\n"
  Just "doctor" -> "Usage: " <> cmdPrefix <> " doctor\n\nCheck GHC, Cabal, terminal capabilities, and hinsight integration.\n"
  _ -> unlines
    [ "buildr v" <> buildrVersionString <> " — compilation renderer and build front-end for Haskell"
    , ""
    , "Usage:"
    , if isPlugin
        then "  cabal buildr [TARGETS] [OPTIONS...] [-- CABAL-ARGS...]"
        else "  buildr build [TARGETS] [OPTIONS...] [-- CABAL-ARGS...]"
    , "  " <> cmdPrefix <> " <command> [ARGS...]"
    , ""
    , "Available Commands:"
    , "  build    Compile Haskell targets with live rendering (default for 'cabal buildr')"
    , "  watch    Continuous rebuild on file modification (zen view by default)"
    , "  why      Explain rebuild reasons and inspect interface diffs"
    , "  replay   Replay a recorded Event Protocol v1 JSON log trace"
    , "  stats    Display estimate accuracy, slowest and heaviest module metrics"
    , "  theme    Manage, preview, and verify WCAG 2.1 contrast for terminal themes"
    , "  doctor   Verify environment, compiler, terminal features, and hinsight gate"
    , ""
    , "Build Options:"
    , "  --view VIEW            Select view: graph (default), dashboard, zen, mosaic, plain, linear"
    , "  --errors STYLE         Select diagnostic layout: classic, friendly"
    , "  --keep-going           Continue compiling unaffected modules after an error"
    , "  --no-keep-going        Halt compilation immediately on first error"
    , "  --explain-holes        Automatically parse and explain typed-hole candidates"
    , "  --json FILE|-          Stream Event Protocol v1 JSON to a file or stdout"
    , "  --record FILE.jsonl    Record deterministic event trace for later replay"
    , "  --theme NAME           Set terminal visual palette (e.g. rasika)"
    , "  --summary              Always print the full summary (a no-op build prints one line)"
    , ""
    , "Cabal Pass-through:"
    , "  Any unfamiliar Cabal options (e.g. -j4, --enable-tests, --dry-run) and"
    , "  all arguments following '--' are passed directly through to Cabal."
    ]
  where
    cmdPrefix = if isPlugin then "cabal buildr" else "buildr"

-- | Formats version identification for buildr.
formatCliVersion :: String
formatCliVersion = "buildr v" <> buildrVersionString

-- | Safe extraction of the first line from a multiline string without partial functions.
safeFirstLine :: String -> String
safeFirstLine s = case lines s of
  (l:_) -> l
  []    -> "unknown"
