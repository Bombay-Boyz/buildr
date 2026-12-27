-- |
-- Module      : Buildr.Error
-- Description : Closed, layered error vocabulary for all buildr pipeline stages.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- This module defines the complete, closed taxonomy of failure modes in buildr,
-- adhering strictly to the Haskell Engineering Standard:
--   * Staged and layered sums (Standard 2.3)
--   * Dedicated error module with descriptive messages (Standard 2.15)
--   * Zero catch-alls or stringly-typed errors (Standard 1.5)
--   * Full totality with explicit exports (Standard 1.1, 2.5)
module Buildr.Error
  ( -- * Top-Level Error Hierarchy
    BuildrError (..)
  , PlanError (..)
  , IpcError (..)
  , ConfigError (..)
  , PersistError (..)

    -- * Error Formatting
  , describeError
  , describePlanError
  , describeIpcError
  , describeConfigError
  , describePersistError
  ) where

import Data.Text (Text)
import Data.Text qualified as T

-- | Closed sum of failures encountered when discovering and parsing Cabal's plan.json.
data PlanError
  = -- | Raised when 'dist-newstyle/cache/plan.json' cannot be found on disk.
    PlanJsonNotFound !FilePath
  | -- | Raised when JSON decoding of plan.json fails at the given path with a parser message.
    PlanJsonParseFailure !FilePath !Text
  deriving stock (Eq, Show)

-- | Closed sum of Unix domain socket / named pipe transport failures.
data IpcError
  = -- | Raised when creating the IPC server socket fails at the given path.
    IpcSocketCreationFailed !FilePath !Text
  | -- | Raised when a wrapper process fails to connect to the parent socket.
    IpcClientConnectionFailed !FilePath !Text
  deriving stock (Eq, Show)

-- | Closed sum of configuration, environment, and CLI validation errors.
data ConfigError
  = -- | Raised when the project GHC version is older than the required 9.10 base.
    ConfigUnsupportedGhcVersion !Text
  | -- | Raised when the detected cabal-install version falls outside supported bounds.
    ConfigUnsupportedCabalVersion !Text
  | -- | Raised when an unrecognised or mutually exclusive configuration option is provided.
    ConfigInvalidOption !Text
  | -- | Raised when parsing a configuration file fails at the given path.
    ConfigParseError !FilePath !Text
  | -- | Raised when reading a configuration file fails due to an I/O error.
    ConfigFileReadError !FilePath !Text
  | -- | Raised when @--record@ and @--json@ point to the same output sink.
    ConfigDuplicateTraceSink !FilePath !FilePath
  deriving stock (Eq, Show)

-- | Closed sum of persistent cache/summary storage and advisory-lock errors.
data PersistError
  = -- | Raised when acquiring an advisory file lock exceeds the budget (microseconds).
    PersistLockTimeout !FilePath !Int
  | -- | Raised when reading, writing, or locking a persistent file fails.
    PersistIoFailure !FilePath !Text
  deriving stock (Eq, Show)

-- | The canonical top-level error type partitioning failures by pipeline stage.
data BuildrError
  = BuildrIpcError !IpcError
  | BuildrConfigError !ConfigError
  | BuildrPersistError !PersistError
  deriving stock (Eq, Show)

-- | Renders a human-readable, descriptive explanation of any 'PlanError'.
describePlanError :: PlanError -> Text
describePlanError = \case
  PlanJsonNotFound path ->
    "Cabal build plan not found at path: " <> T.pack path <> ". Run 'cabal build --dry-run' first."
  PlanJsonParseFailure path reason ->
    "Failed to parse plan.json at " <> T.pack path <> ": " <> reason

-- | Renders a human-readable, descriptive explanation of any 'IpcError'.
describeIpcError :: IpcError -> Text
describeIpcError = \case
  IpcSocketCreationFailed path reason ->
    "Failed to bind buildr IPC socket at " <> T.pack path <> ": " <> reason
  IpcClientConnectionFailed path reason ->
    "buildr-ghc wrapper failed to connect to buildr socket at " <> T.pack path <> ": " <> reason

-- | Renders a human-readable, descriptive explanation of any 'ConfigError'.
describeConfigError :: ConfigError -> Text
describeConfigError = \case
  ConfigUnsupportedGhcVersion v ->
    "Unsupported GHC version " <> v <> ". buildr requires GHC 9.10 or newer."
  ConfigUnsupportedCabalVersion v ->
    "Unsupported cabal-install version " <> v <> ". buildr requires cabal-install 3.12 through 3.16."
  ConfigInvalidOption opt ->
    "Invalid configuration option: " <> opt
  ConfigParseError path reason ->
    "Failed to parse configuration file at " <> T.pack path <> ": " <> reason
  ConfigFileReadError path reason ->
    "Failed to read configuration file at " <> T.pack path <> ": " <> reason
  ConfigDuplicateTraceSink pathA pathB ->
    "Duplicate trace sink: --record ("
      <> T.pack pathA
      <> ") and --json ("
      <> T.pack pathB
      <> ") resolve to the same path."

-- | Renders a human-readable, descriptive explanation of any 'PersistError'.
describePersistError :: PersistError -> Text
describePersistError = \case
  PersistLockTimeout path budgetUs ->
    "Timed out after "
      <> T.pack (show (budgetUs `div` 1000))
      <> " ms waiting for file lock: "
      <> T.pack path
  PersistIoFailure path reason ->
    "Persistence failure at " <> T.pack path <> ": " <> reason

-- | The top-level error describer dispatching to stage-specific describers.
-- Guarantees complete, informative error output without stringly typing.
describeError :: BuildrError -> Text
describeError = \case
  BuildrIpcError e -> describeIpcError e
  BuildrConfigError e -> describeConfigError e
  BuildrPersistError e -> describePersistError e
