-- |
-- Module      : Buildr.Platform.Ipc
-- Description : Windows Named Pipe IPC transport with owner-only ACL and random nonce (audit M-05 / M-07 / M-09).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Platform.Ipc
  ( PlatformConn (..)
  , resolveIpcPath
  , sessionEndpoint
  , createPrivateSessionDir
  , listenEndpoint
  , openConn
  ) where

import Buildr.Error (IpcError (..))
import Buildr.Exception (ignoreSync, renderException, trySync)
import Buildr.Platform.Win32
  ( c_ConnectNamedPipe
  , c_GetCurrentProcessId
  , c_PeekNamedPipe
  , withOwnerOnlySecurityAttributes
  )
import Control.Concurrent (threadDelay, yield)
import Control.Exception (SomeException, bracketOnError, displayException, fromException, throwIO)
import Control.Monad (when)
import Data.Bits ((.|.))
import qualified Data.ByteString as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Word (Word32, Word64)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (nullPtr)
import Foreign.Storable (peek, poke)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import System.Directory (createDirectory, getTemporaryDirectory)
import System.FilePath (takeFileName, (</>))
import System.IO (hClose, hFlush)
import System.IO.Error (isAlreadyExistsError)
import System.Random (StdGen, initStdGen, uniform)
import System.Win32.File (closeHandle, gENERIC_WRITE, oPEN_EXISTING)
import System.Win32.NamedPipes
  ( createNamedPipe
  , pIPE_ACCESS_INBOUND
  , pIPE_READMODE_BYTE
  , pIPE_REJECT_REMOTE_CLIENTS
  , pIPE_TYPE_BYTE
  , pIPE_UNLIMITED_INSTANCES
  )
import qualified System.Win32.NamedPipes as NP
import System.Win32.Types (HANDLE, getLastError, hANDLEToHandle)

-- | One accepted IPC connection: read up to n bytes (empty = EOF), close.
data PlatformConn = PlatformConn
  { pcRecv  :: IO BS.ByteString
  , pcClose :: IO ()
  }

-- | Maps a base name to @\\\\.\\pipe\\buildr-<name>@ on Windows.
resolveIpcPath :: String -> FilePath
resolveIpcPath name = "\\\\.\\pipe\\buildr-" <> name

-- | Returns the Named Pipe endpoint derived from a session directory.
sessionEndpoint :: FilePath -> FilePath
sessionEndpoint sessDir = "\\\\.\\pipe\\buildr-" <> takeFileName sessDir

-- | Creates a fresh session directory under the Windows temp directory using
-- process ID, monotonic time, and a 128-bit random nonce (audit M-07 / M-09).
-- Uses exclusive 'createDirectory' (retrying on collision) instead of
-- 'createDirectoryIfMissing' so a pre-existing directory/symlink is never reused.
createPrivateSessionDir :: IO (Either IpcError FilePath)
createPrivateSessionDir = do
  res <- trySync $ do
    base <- getTemporaryDirectory
    pid <- c_GetCurrentProcessId
    attemptCreate base pid (8 :: Int)
  case res of
    Left ex -> pure (Left (IpcSocketCreationFailed "<runtime dir>" (renderException ex)))
    Right v -> pure v
  where
    attemptCreate _ _ 0 =
      pure (Left (IpcSocketCreationFailed "<session dir>" "exhausted retries creating unique session directory"))
    attemptCreate base pid attempts = do
      t <- getMonotonicTimeNSec
      g0 <- initStdGen
      let (r1, g1) = uniform g0 :: (Word64, StdGen)
          (r2, _)  = uniform g1 :: (Word64, StdGen)
          hex64 x  = let s = showHex x "" in replicate (16 - length s) '0' <> s
          name     = "buildr-session-" <> show pid <> "-" <> show t <> "-" <> hex64 r1 <> hex64 r2
          dir      = base </> name
      eMk <- trySync (createDirectory dir)
      case eMk of
        Right () -> pure (Right dir)
        Left ex
          | maybe False isAlreadyExistsError (fromException ex) ->
              attemptCreate base pid (attempts - 1)
          | otherwise -> throwIO ex

recvPipe :: HANDLE -> IO BS.ByteString -> IO BS.ByteString
recvPipe handle_ readAvail = alloca $ \availPtr -> go (0 :: Int) availPtr
  where
    go spins availPtr = do
      poke availPtr 0
      ok <- c_PeekNamedPipe handle_ nullPtr 0 nullPtr availPtr nullPtr
      if ok == 0
        then pure BS.empty
        else do
          avail <- peek availPtr
          if avail > 0
            then readAvail
            else if spins < 200
              then yield >> go (spins + 1) availPtr
              else threadDelay 1000 >> go spins availPtr

-- | Listener for a Named Pipe using @PIPE_NOWAIT@ polling and an owner-only
-- @SECURITY_ATTRIBUTES@ DACL.
listenEndpoint :: FilePath -> IO (IO (), IO (Maybe PlatformConn), Int -> IO (Maybe PlatformConn), IO (), IO ())
listenEndpoint name = do
  stoppingRef <- newIORef False
  firstH <- newInstance
  pendingRef <- newIORef (Just firstH)
  let waitReady = pure ()
      pollOnce handle_ = do
        ok <- c_ConnectNamedPipe handle_ nullPtr
        if ok
          then pure (Right True)
          else do
            e <- getLastError
            case e of
              535 -> pure (Right True)
              232 -> pure (Right True)
              536 -> pure (Right False)
              _   -> pure (Left (userError ("ConnectNamedPipe failed: " <> show e)))
      waitClient spins handle_ = do
        res <- pollOnce handle_
        case res of
          Left err   -> ioError err
          Right True -> pure True
          Right False -> do
            st <- readIORef stoppingRef
            if st
              then pure False
              else if spins < 200
                then yield >> waitClient (spins + 1) handle_
                else threadDelay 1000 >> waitClient spins handle_
      wrapAccepted handle_ = do
        hdl <- hANDLEToHandle handle_
        pure (PlatformConn (recvPipe handle_ (BS.hGetSome hdl 4096)) (hClose hdl))
      acceptOne = do
        stopping0 <- readIORef stoppingRef
        mPending <- atomicModifyIORef' pendingRef (\p -> (Nothing, p))
        mH <- case mPending of
          Just h  -> pure (Just h)
          Nothing -> if stopping0 then pure Nothing else Just <$> newInstance
        case mH of
          Nothing -> pure Nothing
          Just h  -> do
            unless_stop <- not <$> readIORef stoppingRef
            when unless_stop $ do
              nextE <- trySync newInstance
              case nextE of
                Right nextH -> do
                  stNow <- readIORef stoppingRef
                  if stNow
                    then ignoreSync (closeHandle nextH)
                    else atomicModifyIORef' pendingRef (\_ -> (Just nextH, ()))
                Left _ -> pure ()
            bracketOnError (pure h) closeHandle $ \handle_ -> do
              connected <- waitClient (0 :: Int) handle_
              if not connected
                then ignoreSync (closeHandle handle_) >> pure Nothing
                else Just <$> wrapAccepted handle_
      drainOne _ = do
        mPending <- atomicModifyIORef' pendingRef (\p -> (Nothing, p))
        case mPending of
          Nothing -> pure Nothing
          Just h  -> do
            res <- pollOnce h
            case res of
              Right True -> do
                eConn <- trySync (wrapAccepted h)
                case eConn of
                  Right c -> pure (Just c)
                  Left _  -> ignoreSync (closeHandle h) >> pure Nothing
              _ -> ignoreSync (closeHandle h) >> pure Nothing
      wakeL = writeIORef stoppingRef True
  pure (waitReady, acceptOne, drainOne, closePending pendingRef, wakeL)
  where
    pIPE_NOWAIT :: Word32
    pIPE_NOWAIT = 0x00000001
    newInstance =
      withOwnerOnlySecurityAttributes $ \case
        Nothing ->
          ioError (userError "failed to construct owner-only SECURITY_ATTRIBUTES DACL for Named Pipe")
        mSa@(Just _) ->
          createNamedPipe name pIPE_ACCESS_INBOUND
            (pIPE_TYPE_BYTE .|. pIPE_READMODE_BYTE .|. pIPE_NOWAIT .|. pIPE_REJECT_REMOTE_CLIENTS)
            pIPE_UNLIMITED_INSTANCES 65536 65536 0 mSa
    closePending ref = do
      mH <- atomicModifyIORef' ref (\p -> (Nothing, p))
      case mH of
        Just h  -> ignoreSync (closeHandle h)
        Nothing -> pure ()

openConnOnce :: FilePath -> IO (BS.ByteString -> IO (), IO ())
openConnOnce name = do
  h <- NP.connect name gENERIC_WRITE 0 Nothing oPEN_EXISTING 0 Nothing
  hdl <- hANDLEToHandle h
  pure (\bs -> BS.hPut hdl bs >> hFlush hdl, hClose hdl)

-- | Connects to a Windows Named Pipe endpoint, retrying on ERROR_PIPE_BUSY.
openConn :: FilePath -> IO (BS.ByteString -> IO (), IO ())
openConn name = retryBusy (100 :: Int)
  where
    retryBusy n = do
      eConn <- trySync (openConnOnce name)
      case eConn of
        Right c -> pure c
        Left (ex :: SomeException)
          | n > 0 && (let msg = displayException ex in "busy" `isInfixOf` msg || "231" `isInfixOf` msg) ->
              threadDelay 2000 >> retryBusy (n - 1)
          | otherwise -> throwIO ex
