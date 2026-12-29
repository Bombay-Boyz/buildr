-- |
-- Module      : Buildr.Platform.Signal
-- Description : POSIX process-group signal forwarding and SIGWINCH handling ().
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

import Buildr.Exception (ignoreIO)
import Control.Concurrent (modifyMVar, myThreadId, newMVar)
import Control.Exception (bracket, throwTo)
import Control.Monad (unless)
import GHC.IO.Exception (IOErrorType (..), IOException (..))
import System.Posix.Signals
  ( Handler (Catch)
  , Signal
  , installHandler
  , sigHUP
  , sigINT
  , sigQUIT
  , sigTERM
  , signalProcessGroup
  )
import System.Posix.Signals.Exts (sigWINCH)
import System.Process (ProcessHandle, getPid)

-- | 'False' on POSIX hosts.
isWindowsProcessModel :: Bool
isWindowsProcessModel = False

-- | Forwards a POSIX signal to the child process's process group.
forwardSignalToProcessGroup :: Signal -> ProcessHandle -> IO ()
forwardSignalToProcessGroup sig ph = do
  mPid <- getPid ph
  case mPid of
    Just pid -> ignoreIO (signalProcessGroup sig pid)
    Nothing -> pure ()

-- | Forwards both SIGINT and SIGTERM to the process group.
forwardAbortSignals :: ProcessHandle -> IO ()
forwardAbortSignals ph = do
  forwardSignalToProcessGroup sigINT ph
  forwardSignalToProcessGroup sigTERM ph

-- | Terminates the child process tree via process-group abort signals.
terminateProcessTree :: ProcessHandle -> IO ()
terminateProcessTree = forwardAbortSignals

-- | No-op on POSIX (Job Objects are Windows-only).
withKillOnCloseJob :: ProcessHandle -> IO a -> IO a
withKillOnCloseJob _ action = action

-- | Installs SIGINT/SIGTERM/SIGHUP/SIGQUIT handlers that forward to the child
-- process group and invoke the cancellation callback before interrupting the
-- main thread (R-L05).
withProcessGroupSignals :: ProcessHandle -> IO () -> IO a -> IO a
withProcessGroupSignals ph onAbort action = do
  mainTid <- myThreadId
  abortVar <- newMVar False
  let handleSignal sig = do
        alreadyAborted <- modifyMVar abortVar (\b -> pure (True, b))
        unless alreadyAborted $ do
          forwardSignalToProcessGroup sig ph
          ignoreIO onAbort
          throwTo mainTid (IOError Nothing Interrupted "signal" "interrupted" Nothing Nothing)
      installSig sig = installHandler sig (Catch (handleSignal sig)) Nothing
      restoreSig sig old = installHandler sig old Nothing

  bracket (installSig sigINT) (restoreSig sigINT) $ \_ ->
    bracket (installSig sigTERM) (restoreSig sigTERM) $ \_ ->
      bracket (installSig sigHUP) (restoreSig sigHUP) $ \_ ->
        bracket (installSig sigQUIT) (restoreSig sigQUIT) (const action)

-- | Installs a SIGWINCH listener for terminal window resizes.
withWindowResizeHandler :: IO () -> IO a -> IO a
withWindowResizeHandler onResize action = do
  let installWinch = installHandler sigWINCH (Catch onResize) Nothing
      restoreWinch old = installHandler sigWINCH old Nothing
  bracket installWinch restoreWinch (const action)
