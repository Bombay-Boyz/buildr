{-# LANGUAGE DerivingStrategies #-}
-- |
-- Module      : Buildr.Lock
-- Description : Cross-process OS advisory file locking with bounded backoff.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Uses OS advisory locking (@flock@ on POSIX, @LockFileEx@ on Windows) via
-- @filelock@, so the kernel releases the lock automatically on process death
-- (no stale-lock window or check-then-remove reclaim race).
--
-- The lock file is intentionally never unlinked on release: unlinking breaks
-- mutual exclusion on POSIX because a concurrent waiter can recreate a new
-- inode at the same path and acquire it while the previous owner still holds
-- the old inode's lock. Advisory locks assume a local filesystem.
module Buildr.Lock
  ( LockResult (..)
  , defaultLockBudgetUs
  , withFileLockTimeout
  , withFileLockOrError
  ) where

import Buildr.Error (PersistError (..))
import Buildr.Exception (renderException, trySync)
import Control.Concurrent (threadDelay)
import System.Directory (createDirectoryIfMissing)
import qualified System.FileLock as FL
import System.FilePath (takeDirectory)

-- | Outcome of attempting to acquire an exclusive OS advisory file lock.
data LockResult a
  = Acquired !a
  | LockTimeout !FilePath
  deriving stock (Eq, Show, Functor)

-- | Default budget (5 seconds) when waiting for a contended cache/summary lock.
defaultLockBudgetUs :: Int
defaultLockBudgetUs = 5_000_000

-- | Runs @action@ while holding an exclusive OS advisory lock on
-- @targetPath <> ".lock"@, polling with capped exponential backoff (1 ms to
-- 50 ms) up to @budgetUs@ microseconds.
withFileLockTimeout :: Int -> FilePath -> IO a -> IO (LockResult a)
withFileLockTimeout budgetUs targetPath action = do
  createDirectoryIfMissing True (takeDirectory targetPath)
  go budgetUs 1_000
  where
    lockPath = targetPath <> ".lock"
    go left backoff = do
      r <- FL.withTryFileLock lockPath FL.Exclusive (const action)
      case r of
        Just a -> pure (Acquired a)
        Nothing
          | left <= 0 -> pure (LockTimeout lockPath)
          | otherwise -> do
              let waitUs = min left backoff
              threadDelay waitUs
              go (left - waitUs) (min 50_000 (backoff * 2))

-- | Runs @action@ under an exclusive OS advisory lock, mapping timeouts and
-- synchronous exceptions into structured 'PersistError' values while always
-- propagating asynchronous exceptions.
withFileLockOrError :: Int -> FilePath -> IO a -> IO (Either PersistError a)
withFileLockOrError budgetUs targetPath action = do
  res <- trySync (withFileLockTimeout budgetUs targetPath action)
  pure $ case res of
    Left ex                -> Left (PersistIoFailure targetPath (renderException ex))
    Right (LockTimeout lp) -> Left (PersistLockTimeout lp budgetUs)
    Right (Acquired a)     -> Right a
