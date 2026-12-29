-- |
-- Module      : Buildr.Platform.Fs
-- Description : Windows file-mode stubs and FlushFileBuffers durability helper ().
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

import Buildr.Platform.Win32 (c_CreateFileW, c_FlushFileBuffers, c_GetLastError, closeHandleSafe)
import Control.Concurrent (runInBoundThread)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.Bits ((.|.))
import Data.Word (Word32)
import Foreign.C.String (withCWString)
import Foreign.Ptr (castPtr, nullPtr, plusPtr)

-- | Opaque placeholder file mode on Windows.
type PlatformMode = ()

-- | No-op on Windows (returns 'Nothing').
captureFileMode :: FilePath -> IO (Maybe PlatformMode)
captureFileMode _ = pure Nothing

-- | No-op on Windows.
applyFileMode :: FilePath -> PlatformMode -> IO ()
applyFileMode _ _ = pure ()

-- | Flushes file data and metadata to stable storage via @FlushFileBuffers@ (R-M16).
syncFile :: FilePath -> IO ()
syncFile path =
  let gENERIC_WRITE :: Word32
      gENERIC_WRITE = 0x40000000
      fILE_SHARE_READ :: Word32
      fILE_SHARE_READ = 0x00000001
      fILE_SHARE_WRITE :: Word32
      fILE_SHARE_WRITE = 0x00000002
      oPEN_EXISTING :: Word32
      oPEN_EXISTING = 3
      fILE_ATTRIBUTE_NORMAL :: Word32
      fILE_ATTRIBUTE_NORMAL = 0x00000080
      invalidHandle = nullPtr `plusPtr` (-1)
      openH = withCWString path $ \wpath ->
        c_CreateFileW (castPtr wpath) gENERIC_WRITE (fILE_SHARE_READ .|. fILE_SHARE_WRITE) nullPtr oPEN_EXISTING fILE_ATTRIBUTE_NORMAL nullPtr
   in runInBoundThread $
        bracket openH closeHandleSafe $ \h ->
          if h == nullPtr || h == invalidHandle
            then do
              err <- c_GetLastError
              ioError (userError ("CreateFileW failed for syncFile " <> path <> ": Win32 error " <> show err))
            else do
              ok <- c_FlushFileBuffers h
              when (ok == 0) $ do
                err <- c_GetLastError
                ioError (userError ("FlushFileBuffers failed for " <> path <> ": Win32 error " <> show err))

-- | No-op on Windows: NTFS directory rename durability does not require or
-- permit @FlushFileBuffers@ on directory handles without backup semantics.
syncDir :: FilePath -> IO ()
syncDir _ = pure ()
