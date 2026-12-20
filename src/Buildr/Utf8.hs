{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingStrategies #-}
-- |
-- Module      : Buildr.Utf8
-- Description : Locale-independent text file IO, OS advisory file locking, and durable atomic writes.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Files buildr reads or writes (Haskell sources, .cabal files, buildr.toml,
-- themes, cabal logs) are UTF-8 by definition, whatever the user's locale.
--
--   * 'readUtf8File' decodes leniently for display/parsing logs where U+FFFD
--     replacement is preferable to aborting.
--   * 'readUtf8Strict' rejects invalid UTF-8 bytes with their error message;
--     callers that rewrite user source files MUST use 'readUtf8Strict'.
--   * 'withFileLockTimeout' uses OS advisory locking (@flock@ on POSIX,
--     @LockFileEx@ on Windows) via @filelock@, so the kernel releases the lock
--     automatically on process death (no stale-lock window or reclaim race).
--     The lock file is intentionally never unlinked on release (unlinking
--     breaks mutual exclusion on POSIX). Advisory locks assume a local
--     filesystem.
--   * 'writeFileAtomic' preserves file permissions (POSIX), flushes and
--     @fsync@s the temporary file before atomic rename, and @fsync@s the
--     parent directory afterwards (POSIX).
module Buildr.Utf8
  ( readUtf8File
  , readUtf8Strict
  , writeUtf8File
  , LockResult (..)
  , defaultLockBudgetUs
  , withFileLockTimeout
  , withFileLock
  , writeFileAtomic
  ) where

import Buildr.Exception (ignoreIO, tryIO)
import Control.Concurrent (threadDelay)
import Control.Exception (bracket, onException)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import System.Directory
  ( createDirectoryIfMissing
  , removeFile
  , renameFile
  )
import qualified System.FileLock as FL
import System.FilePath (takeDirectory, takeFileName)
import System.IO (hClose, hFlush, openBinaryTempFile)
#if !defined(mingw32_HOST_OS)
import Control.Monad (void)
import Foreign.C.Types (CInt (..))
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Posix.IO (OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd (..))

foreign import ccall "unistd.h fsync"
  c_fsync :: CInt -> IO CInt

syncPath :: FilePath -> IO ()
syncPath p = ignoreIO $
  bracket (openFd p ReadOnly defaultFileFlags) closeFd $ \(Fd fd) ->
    void (c_fsync fd)
#endif

-- | Reads a UTF-8 file leniently, replacing invalid bytes with @U+FFFD@.
-- Use only for read-only display/parsing; never rewrite the result back to
-- a user source file.
readUtf8File :: FilePath -> IO Text
readUtf8File p = TE.decodeUtf8With TEE.lenientDecode <$> BS.readFile p

-- | Reads a UTF-8 file strictly, returning @Left@ if invalid bytes exist.
readUtf8Strict :: FilePath -> IO (Either Text Text)
readUtf8Strict p = do
  raw <- BS.readFile p
  pure $ case TE.decodeUtf8' raw of
    Left err -> Left (T.pack (show err))
    Right t  -> Right t

-- | Writes UTF-8 encoded text to a file.
writeUtf8File :: FilePath -> Text -> IO ()
writeUtf8File p = BS.writeFile p . TE.encodeUtf8

-- | Outcome of attempting to acquire an exclusive OS advisory file lock.
data LockResult a
  = Acquired !a
  | LockTimeout !FilePath
  deriving stock (Eq, Show, Functor)

-- | Default budget (5 seconds) when waiting for a contended cache/summary lock.
defaultLockBudgetUs :: Int
defaultLockBudgetUs = 5_000_000

-- | Runs @action@ while holding an exclusive OS advisory lock on
-- @targetPath <> ".lock"@, polling with capped exponential backoff up to
-- @budgetUs@ microseconds.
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

-- | Convenience wrapper throwing an 'IOException' if the lock times out after
-- 'defaultLockBudgetUs'.
withFileLock :: FilePath -> IO a -> IO a
withFileLock targetPath action = do
  res <- withFileLockTimeout defaultLockBudgetUs targetPath action
  case res of
    Acquired a       -> pure a
    LockTimeout path -> ioError (userError ("timed out waiting for file lock: " <> path))

-- | Writes bytes via a unique same-directory temporary file, flushes and
-- @fsync@s it (POSIX), preserves the destination file's mode (POSIX), renames
-- atomically, and @fsync@s the parent directory (POSIX). Removes the temp
-- file if any step fails before rename.
writeFileAtomic :: FilePath -> BSL.ByteString -> IO ()
writeFileAtomic path bytes = do
  let dir = takeDirectory path
  createDirectoryIfMissing True dir
#if !defined(mingw32_HOST_OS)
  eMode <- tryIO (fileMode <$> getFileStatus path)
#endif
  (tmpPath, h) <- openBinaryTempFile dir (takeFileName path <> ".tmp")
  let writeAndSwap = do
        BSL.hPut h bytes
        hFlush h
        hClose h
#if !defined(mingw32_HOST_OS)
        syncPath tmpPath
        case eMode of
          Right mode -> setFileMode tmpPath mode
          Left _     -> pure ()
#endif
        renameFile tmpPath path
#if !defined(mingw32_HOST_OS)
        syncPath dir
#endif
      cleanupTmp = do
        ignoreIO (hClose h)
        ignoreIO (removeFile tmpPath)
  writeAndSwap `onException` cleanupTmp
