-- |
-- Module      : Buildr.Platform.Fs
-- Description : POSIX file-mode preservation and fsync durability helpers ().
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Platform.Fs
  ( PlatformMode
  , captureFileMode
  , applyFileMode
  , syncFile
  , syncDir
  ) where

import Buildr.Exception (tryIO)
import Control.Exception (bracket)
import Control.Monad (unless)
import Foreign.C.Error (eBADF, eINVAL, eOPNOTSUPP, eROFS, getErrno, throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (..))
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Posix.IO (OpenFileFlags (cloexec, nofollow), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Types (Fd (..), FileMode)

-- | Opaque POSIX permission mode captured prior to atomic replacement.
newtype PlatformMode = PlatformMode FileMode

foreign import ccall "unistd.h fsync"
  c_fsync :: CInt -> IO CInt

-- | Reads the existing file's POSIX mode, if the destination exists.
captureFileMode :: FilePath -> IO (Maybe PlatformMode)
captureFileMode path = do
  eMode <- tryIO (PlatformMode . fileMode <$> getFileStatus path)
  pure (either (const Nothing) Just eMode)

-- | Applies a previously captured POSIX mode to the replacement temp file.
applyFileMode :: FilePath -> PlatformMode -> IO ()
applyFileMode path (PlatformMode mode) = setFileMode path mode

-- | Flushes file data and metadata to stable storage via @fsync@ with
-- @O_CLOEXEC | O_NOFOLLOW@ (R-L05).
syncFile :: FilePath -> IO ()
syncFile p =
  let flags = defaultFileFlags{cloexec = True, nofollow = True}
   in bracket (openFd p ReadOnly flags) closeFd $ \(Fd fd) ->
        throwErrnoIfMinus1_ "fsync" (c_fsync fd)

-- | Flushes directory entries to stable storage with @O_CLOEXEC | O_NOFOLLOW@,
-- ignoring filesystems that refuse @fsync@ on directories (R-L05).
syncDir :: FilePath -> IO ()
syncDir p =
  let flags = defaultFileFlags{cloexec = True, nofollow = True}
   in bracket (openFd p ReadOnly flags) closeFd $ \(Fd fd) -> do
        rc <- c_fsync fd
        unless (rc == 0) $ do
          err <- getErrno
          unless (err `elem` [eINVAL, eROFS, eOPNOTSUPP, eBADF]) $
            throwErrnoIfMinus1_ "fsync(dir)" (pure rc)
