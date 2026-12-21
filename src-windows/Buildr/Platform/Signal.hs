-- |
-- Module      : Buildr.Platform.Signal
-- Description : Windows Job Object and process-termination signal hooks (audit M-05).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Platform.Signal
  ( isWindowsProcessModel
  , Signal
  , sigINT
  , sigTERM
  , forwardSignalToProcessGroup
  , forwardAbortSignals
  , terminateProcessTree
  , withKillOnCloseJob
  , withProcessGroupSignals
  , withWindowResizeHandler
  ) where

import Buildr.Exception (ignoreIO, ignoreSync, trySync)
import Control.Exception (bracket, onException)
import Control.Monad (void, when)
import Data.Bits ((.|.))
import Data.Word (Word32)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (pokeByteOff, sizeOf)
import System.Process (ProcessHandle, getPid, terminateProcess)

-- | 'True' on Windows hosts.
isWindowsProcessModel :: Bool
isWindowsProcessModel = True

-- | Dummy Signal identifier on Windows systems.
type Signal = Int

-- | Emulated SIGINT constant for Windows.
sigINT :: Signal
sigINT = 2

-- | Emulated SIGTERM constant for Windows.
sigTERM :: Signal
sigTERM = 15

-- | On Windows, terminates the process handle directly.
forwardSignalToProcessGroup :: Signal -> ProcessHandle -> IO ()
forwardSignalToProcessGroup _ ph = ignoreIO (terminateProcess ph)

-- | Forwards both emulated abort signals.
forwardAbortSignals :: ProcessHandle -> IO ()
forwardAbortSignals ph = do
  forwardSignalToProcessGroup sigINT ph
  forwardSignalToProcessGroup sigTERM ph

-- | Terminates the child process tree via Job Object / terminateProcess.
terminateProcessTree :: ProcessHandle -> IO ()
terminateProcessTree ph = ignoreIO (terminateProcess ph)

-- | Attaches a Win32 Job Object with @JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE@.
withKillOnCloseJob :: ProcessHandle -> IO a -> IO a
withKillOnCloseJob ph action = do
  mPid <- either (const Nothing) id <$> trySync (getPid ph)
  case mPid of
    Nothing  -> action
    Just pid ->
      bracket createKillJob closeSafe $ \job ->
        if job == nullPtr
          then action
          else do
            _ <- bracket
              (c_OpenProcess (pROCESS_SET_QUOTA .|. pROCESS_TERMINATE) 0 (pidToWord32 pid))
              closeSafe
              (\procH -> if procH == nullPtr
                           then pure False
                           else (/= 0) <$> c_AssignProcessToJobObject job procH)
            action
  where
    -- Polymorphic so real Windows (Pid = Word32) avoids -Widentities while
    -- Linux scripts/typecheck-windows.sh (Pid = CPid) still type-checks.
    pidToWord32 :: Integral a => a -> Word32
    pidToWord32 = fromIntegral
    jOB_OBJECT_EXTENDED_LIMIT_INFORMATION :: CInt
    jOB_OBJECT_EXTENDED_LIMIT_INFORMATION = 9
    jOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE :: Word32
    jOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE = 0x00002000
    pROCESS_SET_QUOTA :: Word32
    pROCESS_SET_QUOTA = 0x0100
    pROCESS_TERMINATE :: Word32
    pROCESS_TERMINATE = 0x0001
    infoSize :: Int
    infoSize = if sizeOf (nullPtr :: Ptr ()) == 8 then 144 else 112
    createKillJob = do
      job <- c_CreateJobObjectW nullPtr nullPtr
      if job == nullPtr
        then pure nullPtr
        else do
          ok <- allocaBytes infoSize $ \buf -> do
            fillBytes buf 0 infoSize
            pokeByteOff buf 16 jOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE
            c_SetInformationJobObject job jOB_OBJECT_EXTENDED_LIMIT_INFORMATION buf (fromIntegral infoSize)
          if ok /= 0
            then pure job
            else closeSafe job >> pure nullPtr
    closeSafe h =
      when (h /= nullPtr) (ignoreSync (void (c_CloseHandle h)))

foreign import ccall "windows.h CreateJobObjectW"
  c_CreateJobObjectW :: Ptr () -> Ptr () -> IO (Ptr ())

foreign import ccall "windows.h SetInformationJobObject"
  c_SetInformationJobObject :: Ptr () -> CInt -> Ptr () -> Word32 -> IO CInt

foreign import ccall "windows.h AssignProcessToJobObject"
  c_AssignProcessToJobObject :: Ptr () -> Ptr () -> IO CInt

foreign import ccall "windows.h OpenProcess"
  c_OpenProcess :: Word32 -> CInt -> Word32 -> IO (Ptr ())

foreign import ccall "windows.h CloseHandle"
  c_CloseHandle :: Ptr () -> IO CInt

-- | On Windows, attach a kill-on-close Job Object and terminate on escaping exceptions.
withProcessGroupSignals :: ProcessHandle -> IO () -> IO a -> IO a
withProcessGroupSignals ph onAbort action =
  withKillOnCloseJob ph $
    action `onException`
      ( ignoreSync (terminateProcess ph)
          >> ignoreSync onAbort )

-- | Windows has no SIGWINCH; the live loop re-reads terminal size every frame.
withWindowResizeHandler :: IO () -> IO a -> IO a
withWindowResizeHandler _ action = action
