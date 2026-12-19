-- |
-- Module      : Buildr.Utf8
-- Description : Locale-independent text file IO.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Files buildr reads or writes (Haskell sources, .cabal files, buildr.toml,
-- themes, cabal logs) are UTF-8 by definition, whatever the user's locale.
-- @Data.Text.IO.readFile@ decodes with the locale instead, so under
-- @LANG=C@ (common on CI) any non-ASCII character made buildr fail to read
-- its config or silently lose a module graph. Invalid bytes are replaced
-- (U+FFFD) rather than aborting.
module Buildr.Utf8
  ( readUtf8File
  , writeUtf8File
  , withFileLock
  , writeFileAtomic
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket_, catch, onException, try)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Time.Clock (UTCTime, diffUTCTime, getCurrentTime)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , getModificationTime
  , removeDirectory
  , removeFile
  , renameFile
  )
import System.FilePath (takeDirectory, takeFileName)
import System.IO (hClose, openBinaryTempFile)
import System.IO.Error (isAlreadyExistsError)

readUtf8File :: FilePath -> IO Text
readUtf8File p = TE.decodeUtf8With TEE.lenientDecode <$> BS.readFile p

writeUtf8File :: FilePath -> Text -> IO ()
writeUtf8File p = BS.writeFile p . TE.encodeUtf8

-- | Cross-process advisory lock using atomic @createDirectory@ on @path.lock@.
-- Reclaims locks older than 30 seconds (e.g., left behind by SIGKILL) so builds
-- cannot deadlock permanently.
withFileLock :: FilePath -> IO a -> IO a
withFileLock targetPath action = do
  let lockDir = targetPath <> ".lock"
  createDirectoryIfMissing True (takeDirectory targetPath)
  bracket_ (acquire lockDir (0 :: Int)) (release lockDir) action
  where
    maxAttempts = 200 :: Int   -- ~2 seconds at 10 ms backoff
    acquire lockDir n = do
      r <- try (createDirectory lockDir)
      case r of
        Right () -> pure ()
        Left (ex :: IOException)
          | isAlreadyExistsError ex && n < maxAttempts -> do
              whenStale lockDir (n >= 50)
              threadDelay 10_000
              acquire lockDir (n + 1)
          | isAlreadyExistsError ex ->
              ioError (userError ("timed out waiting for lock: " <> lockDir))
          | otherwise -> ioError ex
    whenStale _ False = pure ()
    whenStale lockDir True = do
      eTime <- try (getModificationTime lockDir) :: IO (Either IOException UTCTime)
      case eTime of
        Right mtime -> do
          now <- getCurrentTime
          if diffUTCTime now mtime > 30
            then release lockDir
            else pure ()
        Left _ -> pure ()
    release lockDir = removeDirectory lockDir `catch` \(_ :: IOException) -> pure ()

-- | Writes bytes via a unique same-directory temporary file and atomic rename.
-- Removes the temporary file if writing or renaming fails.
writeFileAtomic :: FilePath -> BSL.ByteString -> IO ()
writeFileAtomic path bytes = do
  let dir = takeDirectory path
  createDirectoryIfMissing True dir
  (tmpPath, h) <- openBinaryTempFile dir (takeFileName path <> ".tmp")
  let writeAndSwap = do
        BSL.hPut h bytes
        hClose h
        renameFile tmpPath path
      cleanupTmp = do
        hClose h `catch` \(_ :: IOException) -> pure ()
        removeFile tmpPath `catch` \(_ :: IOException) -> pure ()
  writeAndSwap `onException` cleanupTmp
