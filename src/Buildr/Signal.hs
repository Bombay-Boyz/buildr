{-# LANGUAGE CPP #-}
-- |
-- Module      : Buildr.Signal
-- Description : Process group signal forwarding, terminal restoration, and graceful cancellation.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Manages POSIX signal interception, child process group propagation, terminal mode
-- restoration, and partial cancellation summary rendering per §20.
-- On Windows, process-tree termination relies on the child having been spawned
-- with @use_process_jobs = True@ (see 'Buildr.Cli.Build'), and
-- 'withKillOnCloseJob' additionally attaches a Win32 Job Object configured
-- with @JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE@ so descendants are terminated if
-- @buildr@ dies unexpectedly. Note: the Windows path has no local runtime
-- coverage on POSIX hosts; see README "Platform support".
module Buildr.Signal
  ( -- * Signal Forwarding & Process Tree Termination
    forwardSignalToProcessGroup
  , forwardAbortSignals
  , terminateProcessTree
  , isWindowsProcessModel
  , withKillOnCloseJob
  , withProcessGroupSignals
  , withWindowResizeHandler
    -- * Terminal State Restoration
  , setupTerminal
  , restoreTerminal
  , withTerminalRestored
    -- * Cancellation Outcomes
  , markModelCancelled
  , formatCancellationSummary
  ) where

import Buildr.Event (BuildOutcome (..))
import Buildr.Model
  ( BuildLifecycle (..)
  , BuildModel (..)
  , ModuleInfo (..)
  , ModuleStatus (..)
  , UnitInfo (..)
  , UnitStatus (..)
  )
import Buildr.View (renderSummaryBlock)
import qualified Data.Map.Strict as Map
#if defined(mingw32_HOST_OS)
import Control.Exception (IOException, SomeException, bracket, bracket_, catch, onException)
import Control.Monad (when)
import Data.Bits ((.|.))
import Data.Word (Word32)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (pokeByteOff, sizeOf)
#else
import Control.Concurrent (myThreadId, newMVar, modifyMVar)
import Control.Exception (IOException, bracket, bracket_, catch, throwTo)
import Control.Monad (unless, when)
import GHC.IO.Exception (IOErrorType (..), IOException (..))
#endif
import Data.Int (Int64)
import Data.Text (Text)
import System.IO
  ( BufferMode (..)
  , hFlush
  , hIsTerminalDevice
  , hSetBuffering
  , hSetEcho
  , stdin
  , stdout
  )
#if !defined(mingw32_HOST_OS)
import System.Posix.Signals
  ( Handler (Catch)
  , Signal
  , installHandler
  , sigINT
  , sigTERM
  , signalProcessGroup
  )
import System.Posix.Signals.Exts (sigWINCH)
#endif
#if defined(mingw32_HOST_OS)
import System.Process (ProcessHandle, getPid, terminateProcess)
#else
import System.Process (ProcessHandle, getPid)
#endif

-- | Indicates whether the host is executing under the Windows process model (Job Objects) rather than POSIX.
isWindowsProcessModel :: Bool
#if defined(mingw32_HOST_OS)
isWindowsProcessModel = True
#else
isWindowsProcessModel = False
#endif

-- | Terminates the child process and its entire sub-process tree using either Windows Job Object termination
-- or POSIX process group signal delivery.
terminateProcessTree :: ProcessHandle -> IO ()
terminateProcessTree ph = do
#if defined(mingw32_HOST_OS)
  terminateProcess ph `catch` ignoreIo
  where
    ignoreIo :: IOException -> IO ()
    ignoreIo _ = pure ()
#else
  forwardAbortSignals ph
#endif

#if defined(mingw32_HOST_OS)
-- | Dummy Signal identifier on Windows systems.
type Signal = Int

-- | Emulated SIGINT constant for Windows.
sigINT :: Signal
sigINT = 2

-- | Emulated SIGTERM constant for Windows.
sigTERM :: Signal
sigTERM = 15

-- | On Windows, forwardSignalToProcessGroup terminates the process handle directly.
forwardSignalToProcessGroup :: Signal -> ProcessHandle -> IO ()
forwardSignalToProcessGroup _ ph = terminateProcess ph `catch` ignoreIo
  where
    ignoreIo :: IOException -> IO ()
    ignoreIo _ = pure ()
#else
-- | Forwards a POSIX signal directly to the child process's process group.
-- When a process is spawned with 'create_group = True', its process group ID
-- equals its PID. Safe against already-terminated processes.
forwardSignalToProcessGroup :: Signal -> ProcessHandle -> IO ()
forwardSignalToProcessGroup sig ph = do
  mPid <- getPid ph
  case mPid of
    Just pid ->
      signalProcessGroup sig pid `catch` ignoreIo
    Nothing -> pure ()
  where
    ignoreIo :: IOException -> IO ()
    ignoreIo _ = pure ()
#endif

-- | Forwards both SIGINT and SIGTERM to the process group.
forwardAbortSignals :: ProcessHandle -> IO ()
forwardAbortSignals ph = do
  forwardSignalToProcessGroup sigINT ph
  forwardSignalToProcessGroup sigTERM ph

-- | Attaches a Win32 Job Object with @JOB_OBJECT_LIMIT_KILL_ON_JOB_CLOSE@ to
-- the child process for the duration of @action@ so the OS terminates any
-- surviving descendants if @buildr@ crashes or exits unexpectedly.
-- Falls back safely if nested job assignment is unavailable; on POSIX this is
-- a no-op.
withKillOnCloseJob :: ProcessHandle -> IO a -> IO a
#if defined(mingw32_HOST_OS)
withKillOnCloseJob ph action = do
  mPid <- getPid ph `catch` (\(_ :: SomeException) -> pure Nothing)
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
            -- Even if assignment fails (e.g. legacy Windows without nested jobs),
            -- proceed normally with use_process_jobs + terminateProcess fallback.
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
      when (h /= nullPtr) $ do
        _ <- c_CloseHandle h `catch` (\(_ :: SomeException) -> pure 0)
        pure ()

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
#else
withKillOnCloseJob _ action = action
#endif

-- | Installs signal interception for SIGINT and SIGTERM, forwarding them
-- to the child process group and invoking the cancellation callback.
withProcessGroupSignals :: ProcessHandle -> IO () -> IO a -> IO a
withProcessGroupSignals ph onAbort action = do
#if defined(mingw32_HOST_OS)
  -- On Windows, attach a kill-on-close Job Object and ensure any exception
  -- escaping the action (including Ctrl+C UserInterrupt) terminates the child
  -- job and invokes the abort callback before rethrowing.
  withKillOnCloseJob ph $
    action `onException`
      ( terminateProcess ph `catch` (\(_ :: SomeException) -> pure ())
          >> onAbort `catch` (\(_ :: SomeException) -> pure ()) )
#else
  mainTid <- myThreadId
  abortVar <- newMVar False
  let handleSignal sig = do
        alreadyAborted <- modifyMVar abortVar (\b -> pure (True, b))
        unless alreadyAborted $ do
          forwardSignalToProcessGroup sig ph
          onAbort `catch` ignoreIo
          throwTo mainTid (IOError Nothing Interrupted "signal" "interrupted" Nothing Nothing)
      ignoreIo :: IOException -> IO ()
      ignoreIo _ = pure ()
      installSig sig = installHandler sig (Catch (handleSignal sig)) Nothing
      restoreSig sig old = installHandler sig old Nothing

  bracket (installSig sigINT) (\old -> restoreSig sigINT old) $ \_ ->
    bracket (installSig sigTERM) (\old -> restoreSig sigTERM old) $ \_ ->
      action
#endif

-- | Installs a SIGWINCH listener that triggers an action whenever the terminal window is resized.
withWindowResizeHandler :: IO () -> IO a -> IO a
#if defined(mingw32_HOST_OS)
-- Windows has no SIGWINCH; the live loop re-reads the size on every frame.
withWindowResizeHandler _ action = action
#else
withWindowResizeHandler onResize action = do
  let installWinch = installHandler sigWINCH (Catch onResize) Nothing
      restoreWinch old = installHandler sigWINCH old Nothing
  bracket installWinch restoreWinch (const action)
#endif

-- | Configures terminal settings: hides cursor and disables echo/buffering when attached to a TTY.
setupTerminal :: Bool -> IO ()
setupTerminal isTty = do
  -- cursor sequences only to a real terminal: never into logs or CI output
  outTty <- hIsTerminalDevice stdout
  when outTty (putStr "\ESC[?25l" >> hFlush stdout)
  when isTty $ do
    hSetBuffering stdin NoBuffering `catch` ignoreIo
    hSetEcho stdin False `catch` ignoreIo
  where
    ignoreIo :: IOException -> IO ()
    ignoreIo _ = pure ()

-- | Guarantees terminal restoration: reveals cursor, restores line buffering, and enables echo.
restoreTerminal :: Bool -> IO ()
restoreTerminal isTty = do
  outTty <- hIsTerminalDevice stdout
  when outTty (putStr "\ESC[?25h" >> hFlush stdout)
  when isTty $ do
    hSetEcho stdin True `catch` ignoreIo
    hSetBuffering stdin LineBuffering `catch` ignoreIo
  where
    ignoreIo :: IOException -> IO ()
    ignoreIo _ = pure ()

-- | Exception-safe wrapper guaranteeing terminal restoration under all exit paths
-- including asynchronous exceptions, interrupts, and early exits.
withTerminalRestored :: Bool -> IO a -> IO a
withTerminalRestored isTty =
  bracket_ (setupTerminal isTty) (restoreTerminal isTty)

-- | Updates the pure model to record cancellation per §20 (audit F-06):
-- marks lifecycle as 'BuildCancelled', zeroes busy slots, settles any
-- pending/compiling modules as 'ModNotReached', and stops unfinished units
-- so model invariants hold on the cancelled state.
markModelCancelled :: BuildModel -> BuildModel
markModelCancelled model = model
  { bmLifecycle = BuildFinished BuildCancelled
  , bmBusySlots = 0
  , bmUnits     = Map.map settleUnit (bmUnits model)
  }
  where
    settleMod m = case miStatus m of
      ModPending     -> m { miStatus = ModNotReached }
      ModCompiling _ -> m { miStatus = ModNotReached }
      _              -> m
    isUnfinished m = case miStatus m of
      ModPending     -> True
      ModCompiling _ -> True
      _              -> False
    settleUnit u =
      let hasUnfinished = any isUnfinished (Map.elems (uiModules u))
      in case uiStatus u of
           UnitPlanned | hasUnfinished ->
             u { uiStatus = UnitStopped, uiModules = Map.map settleMod (uiModules u) }
           UnitBuilding _ ->
             u { uiStatus = UnitStopped, uiModules = Map.map settleMod (uiModules u) }
           _ -> u

-- | Formats an honest partial summary block documenting completed modules and elapsed time.
formatCancellationSummary :: BuildModel -> Int64 -> Text
formatCancellationSummary model wallNs =
  renderSummaryBlock (markModelCancelled model) wallNs
