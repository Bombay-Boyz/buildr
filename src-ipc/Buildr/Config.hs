-- |
-- Module      : Buildr.Config
-- Description : Configuration file resolution, TOML decoding, and precedence merging.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Implements configuration file discovery, strict TOML 1.0 decoding via
-- @toml-reader@ (audit M-06), and hierarchical precedence merging per §18:
--   CLI flags > Project configuration (buildr.toml) > User configuration (config.toml) > Built-in defaults.
module Buildr.Config
  ( -- * Configuration Types
    BuildConfig (..)
  , ResolvedBuildConfig (..)
  , emptyBuildConfig
  , defaultBuildConfig
    -- * Precedence Resolution
  , resolveBuildConfig
    -- * TOML Parsing
  , parseTomlConfig
  , parseTomlLine
    -- * Configuration Discovery & Loading
  , loadConfigFile
  , findProjectConfigFile
  , findUserConfigFile
  , resolveEffectiveConfig
  ) where

import Buildr.Error (ConfigError (..))
import Buildr.Event (ErrorStyle (..))
import Buildr.Exception (tryIO)
import Buildr.Grammar (ViewMode (..), parseViewModeText)
import Buildr.Theme (Theme (themeName), builtinThemes, getThemeByName)
import Buildr.Utf8 (readUtf8File)
import Control.Applicative ((<|>))
import Control.Monad (foldM)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory
  ( XdgDirectory (XdgConfig)
  , canonicalizePath
  , doesFileExist
  , getCurrentDirectory
  , getHomeDirectory
  , getXdgDirectory
  )
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import qualified TOML

-- | Partial configuration values collected from CLI or configuration files.
data BuildConfig = BuildConfig
  { cfgViewMode     :: !(Maybe ViewMode)
  , cfgErrorStyle   :: !(Maybe ErrorStyle)
  , cfgKeepGoing    :: !(Maybe Bool)
  , cfgExplainHoles :: !(Maybe Bool)
  , cfgThemeName    :: !(Maybe String)
  } deriving stock (Eq, Show)

-- | Monoidal composition representing left-biased precedence override:
-- @a <> b@ yields @a@'s setting if present, otherwise falling back to @b@'s.
instance Semigroup BuildConfig where
  a <> b = BuildConfig
    { cfgViewMode     = cfgViewMode a <|> cfgViewMode b
    , cfgErrorStyle   = cfgErrorStyle a <|> cfgErrorStyle b
    , cfgKeepGoing    = cfgKeepGoing a <|> cfgKeepGoing b
    , cfgExplainHoles = cfgExplainHoles a <|> cfgExplainHoles b
    , cfgThemeName    = cfgThemeName a <|> cfgThemeName b
    }

instance Monoid BuildConfig where
  mempty = BuildConfig Nothing Nothing Nothing Nothing Nothing

-- | An empty 'BuildConfig' with all fields unset.
emptyBuildConfig :: BuildConfig
emptyBuildConfig = mempty

-- | Fully resolved configuration with all defaults applied.
data ResolvedBuildConfig = ResolvedBuildConfig
  { resViewMode     :: !ViewMode
  , resErrorStyle   :: !ErrorStyle
  , resKeepGoing    :: !Bool
  , resExplainHoles :: !Bool
  , resThemeName    :: !(Maybe String)
  } deriving stock (Eq, Show)

-- | Built-in fallback defaults per §18.
defaultBuildConfig :: ResolvedBuildConfig
defaultBuildConfig = ResolvedBuildConfig
  { resViewMode     = ViewDashboard
  , resErrorStyle   = ErrorClassic
  , resKeepGoing    = False
  , resExplainHoles = False
  , resThemeName    = Nothing
  }

-- | Merges CLI flags, project configuration, and user configuration against built-in defaults.
resolveBuildConfig :: BuildConfig -> BuildConfig -> BuildConfig -> ResolvedBuildConfig
resolveBuildConfig cli proj user =
  let merged = cli <> proj <> user
  in ResolvedBuildConfig
    { resViewMode     = fromMaybe (resViewMode defaultBuildConfig) (cfgViewMode merged)
    , resErrorStyle   = fromMaybe (resErrorStyle defaultBuildConfig) (cfgErrorStyle merged)
    , resKeepGoing    = fromMaybe (resKeepGoing defaultBuildConfig) (cfgKeepGoing merged)
    , resExplainHoles = fromMaybe (resExplainHoles defaultBuildConfig) (cfgExplainHoles merged)
    , resThemeName    = cfgThemeName merged <|> resThemeName defaultBuildConfig
    }

-- | Recognized section names whose keys configure 'BuildConfig'.
activeSections :: [Text]
activeSections = ["build", "buildr", "defaults"]

-- | Accepted key names (normalized: lowercase, dashes instead of underscores).
acceptedKeys :: [Text]
acceptedKeys = ["view", "errors", "keep-going", "explain-holes", "theme"]

-- | Normalizes key names by lowering case and converting underscores to dashes.
normalizeKey :: Text -> Text
normalizeKey = T.replace "_" "-" . T.toLower . T.strip

-- | Decodes a single normalized TOML key/value pair into a 'BuildConfig' updater.
-- Rejects unknown keys and wrong value types (fail-closed, audit M-06).
applyTomlEntry :: Text -> TOML.Value -> Either Text (BuildConfig -> BuildConfig)
applyTomlEntry rawKey val = case normalizeKey rawKey of
  "view" -> expectString "view" val >>= \s ->
    case parseViewModeText (T.toLower (T.strip s)) of
      Right vm -> Right (\c -> c { cfgViewMode = Just vm })
      Left err -> Left err
  "errors" -> expectString "errors" val >>= \s ->
    case T.toLower (T.strip s) of
      "classic"  -> Right (\c -> c { cfgErrorStyle = Just ErrorClassic })
      "friendly" -> Right (\c -> c { cfgErrorStyle = Just ErrorFriendly })
      other      -> Left ("Unknown error style: " <> other)
  "keep-going" -> expectBool "keep-going" val >>= \b ->
    Right (\c -> c { cfgKeepGoing = Just b })
  "explain-holes" -> expectBool "explain-holes" val >>= \b ->
    Right (\c -> c { cfgExplainHoles = Just b })
  "theme" -> expectString "theme" val >>= \s ->
    let name = T.strip s
    in case getThemeByName name of
         Just _  -> Right (\c -> c { cfgThemeName = Just (T.unpack name) })
         Nothing ->
           let accepted = T.intercalate ", " (map themeName builtinThemes)
           in Left ("Unknown theme: '" <> name <> "'. Expected one of: " <> accepted <> ".")
  other ->
    Left ("Unknown config key: '" <> other <> "'. Expected one of: "
          <> T.intercalate ", " acceptedKeys <> ".")
  where
    expectString _ (TOML.String s) = Right s
    expectString k v = Left ("Expected string for '" <> k <> "', got: " <> TOML.renderValue v)
    expectBool _ (TOML.Boolean b) = Right b
    expectBool k v = Left ("Expected boolean for '" <> k <> "', got: " <> TOML.renderValue v)

-- | Parses a single TOML @key = value@ assignment via @toml-reader@.
parseTomlLine :: Text -> Text -> Either Text (BuildConfig -> BuildConfig)
parseTomlLine rawKey rawVal =
  case TOML.decode (rawKey <> " = " <> rawVal) of
    Left err -> Left (TOML.renderTOMLError err)
    Right tbl -> case Map.toList tbl of
      [(k, v)] -> applyTomlEntry k v
      _        -> Left ("Expected a single TOML key/value assignment, got: " <> rawKey <> " = " <> rawVal)

-- | Strict TOML 1.0 parser converting configuration text into 'BuildConfig'.
-- Accepts top-level keys and tables named @[build]@, @[buildr]@, or @[defaults]@.
-- Unknown keys inside top-level or active sections are rejected; other top-level
-- sections (e.g. @[custom]@) are left untouched.
parseTomlConfig :: Text -> Either Text BuildConfig
parseTomlConfig input =
  case TOML.decode input of
    Left err  -> Left (TOML.renderTOMLError err)
    Right tbl -> decodeRoot tbl
  where
    decodeRoot tbl = foldM stepRoot emptyBuildConfig (Map.toList tbl)
    stepRoot acc (k, v) = case v of
      TOML.Table sub
        | T.toLower k `elem` activeSections -> decodeSection acc sub
        | otherwise -> Right acc
      _ -> do
        f <- applyTomlEntry k v
        pure (f acc)
    decodeSection acc sub = foldM (\c (k, v) -> ($ c) <$> applyTomlEntry k v) acc (Map.toList sub)

-- | Loads and parses a TOML configuration file from disk.
loadConfigFile :: FilePath -> IO (Either ConfigError BuildConfig)
loadConfigFile path = do
  eContent <- tryIO (readUtf8File path)
  case eContent of
    Left _ -> pure (Left (ConfigFileReadError path "Failed to read file"))
    Right content -> case parseTomlConfig content of
      Left err  -> pure (Left (ConfigParseError path err))
      Right cfg -> pure (Right cfg)

-- | Discovers the project-level @buildr.toml@ starting from the current directory
-- and searching up to project markers or root.
findProjectConfigFile :: IO (Maybe FilePath)
findProjectConfigFile = do
  cwd <- getCurrentDirectory
  searchDir cwd
  where
    searchDir dir = do
      let candidate = dir </> "buildr.toml"
      exists <- doesFileExist candidate
      if exists
        then Just <$> canonicalizePath candidate
        else do
          let parent = takeDirectory dir
          if parent == dir
            then pure Nothing
            else do
              let isBoundary = dir </> "cabal.project"
              hasBoundary <- doesFileExist isBoundary
              if hasBoundary
                then pure Nothing
                else searchDir parent

-- | Discovers the user-level @config.toml@ per §18:
-- Checks @$XDG_CONFIG_HOME/buildr/config.toml@, falling back to @~/.config/buildr/config.toml@.
findUserConfigFile :: IO (Maybe FilePath)
findUserConfigFile = do
  mXdgEnv <- lookupEnv "XDG_CONFIG_HOME"
  case mXdgEnv of
    Just xdgDir | not (null xdgDir) -> do
      let path = xdgDir </> "buildr" </> "config.toml"
      exists <- doesFileExist path
      if exists
        then Just <$> canonicalizePath path
        else fallbackHomeConfig
    _ -> fallbackHomeConfig
  where
    fallbackHomeConfig = do
      stdXdg <- getXdgDirectory XdgConfig "buildr/config.toml"
      existsStd <- doesFileExist stdXdg
      if existsStd
        then Just <$> canonicalizePath stdXdg
        else do
          home <- getHomeDirectory
          let legacyPath = home </> ".config" </> "buildr" </> "config.toml"
          existsLegacy <- doesFileExist legacyPath
          if existsLegacy
            then Just <$> canonicalizePath legacyPath
            else pure Nothing

-- | Orchestrates complete configuration resolution:
-- Searches and parses project and user configuration files, then merges them with CLI options.
resolveEffectiveConfig :: BuildConfig -> IO (Either ConfigError ResolvedBuildConfig)
resolveEffectiveConfig cliCfg = do
  mProjPath <- findProjectConfigFile
  mProjCfg <- case mProjPath of
    Just path -> loadConfigFile path
    Nothing   -> pure (Right emptyBuildConfig)

  case mProjCfg of
    Left err -> pure (Left err)
    Right projCfg -> do
      mUserPath <- findUserConfigFile
      mUserCfg <- case mUserPath of
        Just path -> loadConfigFile path
        Nothing   -> pure (Right emptyBuildConfig)

      case mUserCfg of
        Left err -> pure (Left err)
        Right userCfg ->
          let resolved = resolveBuildConfig cliCfg projCfg userCfg
          in case resThemeName resolved of
               Just tName
                 | Nothing <- getThemeByName (T.pack tName) ->
                     let accepted = T.intercalate ", " (map themeName builtinThemes)
                     in pure (Left (ConfigInvalidOption ("Unknown theme: '" <> T.pack tName <> "'. Expected one of: " <> accepted <> ".")))
               _ -> pure (Right resolved)
