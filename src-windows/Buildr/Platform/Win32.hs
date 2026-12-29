{-# LANGUAGE CApiFFI #-}

-- |
-- Module      : Buildr.Platform.Win32
-- Description : Consolidated Windows FFI bindings using CApiFFI ().
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Centralizes every Win32 FFI binding that is not already exposed by the
-- @Win32@ package into one module using @capi@ so the C compiler selects the
-- exact ABI/calling convention from the Windows SDK headers. Reuses
-- 'System.Win32.File.closeHandle' instead of binding @CloseHandle@ directly.
module Buildr.Platform.Win32
  ( -- * Console VT Processing
    c_GetStdHandle
  , c_GetConsoleMode
  , c_SetConsoleMode

    -- * Job Objects
  , c_CreateJobObjectW
  , c_SetInformationJobObject
  , c_AssignProcessToJobObject
  , c_OpenProcess
  , closeHandleSafe

    -- * File Durability
  , c_CreateFileW
  , c_FlushFileBuffers

    -- * Named Pipes & Overlapped I/O
  , c_ConnectNamedPipeErr
  , c_ReadFileErr
  , c_WriteFileErr
  , c_GetLastError
  , c_CreateEventW
  , c_SetEvent
  , c_ResetEvent
  , c_WaitForSingleObject
  , c_WaitForMultipleObjects
  , c_CancelIoEx
  , c_GetOverlappedResultErr
  , c_GetOverlappedResultNowErr
  , c_PeekNamedPipeErr

    -- * Process Identity & Owner-Only Security Attributes
  , c_GetCurrentProcessId
  , withOwnerOnlySecurityAttributes
  ) where

import Buildr.Exception (ignoreSync)
import Control.Exception (bracket, bracket_)
import Control.Monad (void, when)
import Data.Word (Word32)
import Foreign.C.String (withCWString)
import Foreign.C.Types (CInt (..), CULong (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, poke, pokeByteOff, sizeOf)
import System.Win32.File (SECURITY_ATTRIBUTES, closeHandle)
import System.Win32.Types (HANDLE)

foreign import capi "windows.h GetStdHandle"
  c_GetStdHandle :: Word32 -> IO (Ptr ())

foreign import capi "windows.h GetConsoleMode"
  c_GetConsoleMode :: Ptr () -> Ptr CULong -> IO CInt

foreign import capi "windows.h SetConsoleMode"
  c_SetConsoleMode :: Ptr () -> Word32 -> IO CInt

foreign import capi "windows.h CreateJobObjectW"
  c_CreateJobObjectW :: Ptr () -> Ptr () -> IO (Ptr ())

foreign import capi "windows.h SetInformationJobObject"
  c_SetInformationJobObject :: Ptr () -> CInt -> Ptr () -> Word32 -> IO CInt

foreign import capi "windows.h AssignProcessToJobObject"
  c_AssignProcessToJobObject :: Ptr () -> Ptr () -> IO CInt

foreign import capi "windows.h OpenProcess"
  c_OpenProcess :: Word32 -> CInt -> Word32 -> IO (Ptr ())

foreign import capi unsafe "windows.h CreateFileW"
  c_CreateFileW :: Ptr () -> Word32 -> Word32 -> Ptr () -> Word32 -> Word32 -> HANDLE -> IO HANDLE

foreign import capi safe "windows.h FlushFileBuffers"
  c_FlushFileBuffers :: HANDLE -> IO CInt

foreign import ccall unsafe "buildr_connect_named_pipe"
  c_ConnectNamedPipeErr :: HANDLE -> Ptr () -> Ptr Word32 -> IO CInt

foreign import ccall unsafe "buildr_read_file"
  c_ReadFileErr :: HANDLE -> Ptr () -> Word32 -> Ptr CULong -> Ptr () -> Ptr Word32 -> IO CInt

foreign import ccall unsafe "buildr_write_file"
  c_WriteFileErr :: HANDLE -> Ptr () -> Word32 -> Ptr CULong -> Ptr () -> Ptr Word32 -> IO CInt

foreign import capi unsafe "windows.h GetLastError"
  c_GetLastError :: IO Word32

foreign import capi unsafe "windows.h CreateEventW"
  c_CreateEventW :: Ptr () -> CInt -> CInt -> Ptr () -> IO HANDLE

foreign import capi unsafe "windows.h SetEvent"
  c_SetEvent :: HANDLE -> IO CInt

foreign import capi unsafe "windows.h ResetEvent"
  c_ResetEvent :: HANDLE -> IO CInt

foreign import capi safe "windows.h WaitForSingleObject"
  c_WaitForSingleObject :: HANDLE -> Word32 -> IO Word32

foreign import capi safe "windows.h WaitForMultipleObjects"
  c_WaitForMultipleObjects :: Word32 -> Ptr HANDLE -> CInt -> Word32 -> IO Word32

foreign import capi unsafe "windows.h CancelIoEx"
  c_CancelIoEx :: HANDLE -> Ptr () -> IO CInt

foreign import ccall safe "buildr_get_overlapped_result"
  c_GetOverlappedResultErr :: HANDLE -> Ptr () -> Ptr CULong -> CInt -> Ptr Word32 -> IO CInt

foreign import ccall unsafe "buildr_get_overlapped_result"
  c_GetOverlappedResultNowErr :: HANDLE -> Ptr () -> Ptr CULong -> CInt -> Ptr Word32 -> IO CInt

foreign import ccall unsafe "buildr_peek_named_pipe"
  c_PeekNamedPipeErr :: HANDLE -> Ptr CULong -> Ptr Word32 -> IO CInt

foreign import capi "windows.h GetCurrentProcessId"
  c_GetCurrentProcessId :: IO Word32

foreign import capi "sddl.h ConvertStringSecurityDescriptorToSecurityDescriptorW"
  c_ConvertStringSecurityDescriptorToSecurityDescriptorW ::
    Ptr () -> Word32 -> Ptr (Ptr ()) -> Ptr CULong -> IO CInt

foreign import capi "windows.h LocalFree"
  c_LocalFree :: Ptr () -> IO (Ptr ())

-- | Closes a Win32 HANDLE via the @Win32@ package binding, ignoring failures.
closeHandleSafe :: HANDLE -> IO ()
closeHandleSafe h =
  let invalidHandle = nullPtr `plusPtr` (-1)
   in when (h /= nullPtr && h /= invalidHandle) (ignoreSync (closeHandle h))

-- | Builds a @SECURITY_ATTRIBUTES@ struct with a protected owner-only DACL
-- (@D:P(A;;GA;;;OW)(A;;GA;;;SY)(A;;GA;;;BA)@) for Named Pipe creation so other
-- local users cannot connect to or squat the session pipe.
-- Passes 'Nothing' if descriptor conversion fails so callers can decide policy.
withOwnerOnlySecurityAttributes :: (Maybe (Ptr SECURITY_ATTRIBUTES) -> IO a) -> IO a
withOwnerOnlySecurityAttributes action =
  let sddl = "D:P(A;;GA;;;OW)(A;;GA;;;SY)(A;;GA;;;BA)"
      sddlRevision1 :: Word32
      sddlRevision1 = 1
      ptrSize = sizeOf (nullPtr :: Ptr ())
      saSize = 3 * ptrSize
   in withCWString sddl $ \wstr ->
        alloca $ \sdOutPtr -> do
          poke sdOutPtr nullPtr
          ok <-
            c_ConvertStringSecurityDescriptorToSecurityDescriptorW
              (castPtr wstr)
              sddlRevision1
              sdOutPtr
              nullPtr
          if ok == 0
            then action Nothing
            else bracket (peek sdOutPtr) freeSd $ \sd ->
              if sd == nullPtr
                then action Nothing
                else allocaBytes saSize $ \saBuf -> do
                  fillBytes saBuf 0 saSize
                  pokeByteOff saBuf 0 (fromIntegral saSize :: Word32)
                  pokeByteOff saBuf ptrSize sd
                  pokeByteOff saBuf (2 * ptrSize) (0 :: Word32)
                  bracket_ (pure ()) (pure ()) (action (Just (castPtr saBuf)))
 where
  freeSd sd = when (sd /= nullPtr) (ignoreSync (void (c_LocalFree sd)))
