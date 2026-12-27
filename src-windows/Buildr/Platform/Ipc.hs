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
  , c_GetLastError
  , c_ReadFile
  , c_WriteFile
  , withOwnerOnlySecurityAttributes
  )
import Control.Concurrent (threadDelay, yield)
import Control.Exception (SomeException, displayException, fromException, onException, throwIO)
import Control.Monad (replicateM, when)
import Data.Bits ((.|.))
import qualified Data.ByteString as BS
import Data.Char (toLower)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Word (Word32, Word64)
import Foreign.C.Types (CULong)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, poke)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import System.Directory (createDirectory, getTemporaryDirectory)
import System.FilePath (takeFileName, (</>))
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
import System.Win32.Types (HANDLE)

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

recvPipe :: HANDLE -> IO BS.ByteString
recvPipe handle_ = allocaBytes 4096 $ \buf ->
  alloca $ \(nReadPtr :: Ptr CULong) -> go (0 :: Int) buf nReadPtr
  where
    go spins buf nReadPtr = do
      poke nReadPtr 0
      ok <- c_ReadFile handle_ buf 4096 nReadPtr nullPtr
      if ok /= 0
        then do
          n <- fromIntegral <$> peek nReadPtr
          if n > 0
            then BS.packCStringLen (castPtr buf, n)
            else waitMore spins buf nReadPtr
        else do
          e <- c_GetLastError
          case e of
            234 -> do -- ERROR_MORE_DATA
              n <- fromIntegral <$> peek nReadPtr
              if n > 0
                then BS.packCStringLen (castPtr buf, n)
                else waitMore spins buf nReadPtr
            232 -> waitMore spins buf nReadPtr -- ERROR_NO_DATA (PIPE_NOWAIT empty, still open)
            109 -> pure BS.empty                -- ERROR_BROKEN_PIPE (true EOF)
            233 -> pure BS.empty                -- ERROR_PIPE_NOT_CONNECTED (EOF)
            _   -> ioError (userError ("ReadFile failed: " <> show e))
    waitMore spins buf nReadPtr
      | spins < 200 = yield >> go (spins + 1) buf nReadPtr
      | otherwise   = threadDelay 1000 >> go spins buf nReadPtr

-- | Listener for a Named Pipe using @PIPE_NOWAIT@ polling, a pre-created
-- pool of listening instances (preventing @ERROR_PIPE_BUSY@ under bursts), and
-- an owner-only @SECURITY_ATTRIBUTES@ DACL.
listenEndpoint :: FilePath -> IO (IO (), IO (Maybe PlatformConn), Int -> IO (Maybe PlatformConn), IO (), IO ())
listenEndpoint name = do
  stoppingRef <- newIORef False
  initialPool <- replicateM poolSize newInstance
  pendingRef <- newIORef initialPool
  let waitReady = pure ()
      pollOnce handle_ = do
        ok <- c_ConnectNamedPipe handle_ nullPtr
        if ok
          then pure (Right True)
          else do
            e <- c_GetLastError
            case e of
              535 -> pure (Right True)   -- ERROR_PIPE_CONNECTED
              232 -> pure (Right True)   -- ERROR_NO_DATA (client sent & closed)
              109 -> pure (Right True)   -- ERROR_BROKEN_PIPE (client wrote & closed before connect poll)
              536 -> pure (Right False)  -- ERROR_PIPE_LISTENING
              _   -> pure (Left (userError ("ConnectNamedPipe failed: " <> show e)))
      -- Round-robin poll across pooled pipe handles until one connects or stopping.
      -- Each handle stays in 'pendingRef' except during its single poll call, and
      -- 'onException' returns it so async cancellation never drops a connected client.
      findConnected remainingInRound spins = do
        st <- readIORef stoppingRef
        if st
          then pure Nothing
          else do
            mH <- atomicModifyIORef' pendingRef $ \case
              []       -> ([], Nothing)
              (h : hs) -> (hs, Just h)
            case mH of
              Nothing -> do
                nextE <- trySync newInstance
                case nextE of
                  Right h -> do
                    atomicModifyIORef' pendingRef (\q -> (q <> [h], ()))
                    findConnected 1 spins
                  Left _ -> pure Nothing
              Just h -> do
                res <- pollOnce h `onException`
                  atomicModifyIORef' pendingRef (\q -> (q <> [h], ()))
                case res of
                  Right True -> do
                    ensurePool
                    pure (Just h)
                  Right False -> do
                    atomicModifyIORef' pendingRef (\q -> (q <> [h], ()))
                    if remainingInRound > 1
                      then findConnected (remainingInRound - 1) spins
                      else do
                        stAfter <- readIORef stoppingRef
                        if stAfter
                          then pure Nothing
                          else do
                            if spins < 200
                              then yield >> findConnected poolSize (spins + 1)
                              else threadDelay 1000 >> findConnected poolSize spins
                  Left err -> do
                    putStrLn ("buildr-ipc: " <> displayException err)
                    ignoreSync (closeHandle h)
                    findConnected (max 1 (remainingInRound - 1)) spins
      ensurePool = do
        st <- readIORef stoppingRef
        when (not st) $ do
          cur <- length <$> readIORef pendingRef
          when (cur < poolSize) $ do
            nextE <- trySync newInstance
            case nextE of
              Right nextH -> do
                stNow <- readIORef stoppingRef
                if stNow
                  then ignoreSync (closeHandle nextH)
                  else atomicModifyIORef' pendingRef (\q -> (q <> [nextH], ()))
              Left _ -> pure ()
      wrapAccepted handle_ =
        pure (PlatformConn (recvPipe handle_) (ignoreSync (closeHandle handle_)))
      acceptOne = do
        stopping0 <- readIORef stoppingRef
        if stopping0
          then pure Nothing
          else do
            mH <- findConnected poolSize (0 :: Int)
            case mH of
              Nothing -> pure Nothing
              Just h  -> Just <$> wrapAccepted h
      drainOne _ = do
        hs <- atomicModifyIORef' pendingRef (\q -> ([], q))
        drainScan hs
        where
          drainScan [] = pure Nothing
          drainScan (h : rest) = do
            res <- pollOnce h
            case res of
              Right True -> do
                eConn <- trySync (wrapAccepted h)
                case eConn of
                  Right c -> do
                    atomicModifyIORef' pendingRef (\q -> (rest <> q, ()))
                    pure (Just c)
                  Left _ -> ignoreSync (closeHandle h) >> drainScan rest
              Right False -> do
                ignoreSync (closeHandle h)
                drainScan rest
              Left err -> do
                putStrLn ("buildr-ipc: drain " <> displayException err)
                ignoreSync (closeHandle h)
                drainScan rest
      wakeL = writeIORef stoppingRef True
  pure (waitReady, acceptOne, drainOne, closePending pendingRef, wakeL)
  where
    poolSize :: Int
    poolSize = 16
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
      hs <- atomicModifyIORef' ref (\q -> ([], q))
      mapM_ (ignoreSync . closeHandle) hs

openConnOnce :: FilePath -> IO (BS.ByteString -> IO (), IO ())
openConnOnce name = do
  h <- NP.connect name gENERIC_WRITE 0 Nothing oPEN_EXISTING 0 Nothing
  let writeAll bs = BS.useAsCStringLen bs $ \(ptr, len) ->
        go (castPtr ptr) len
      go _ 0 = pure ()
      go p remaining = alloca $ \(writtenPtr :: Ptr CULong) -> do
        poke writtenPtr 0
        ok <- c_WriteFile h p (fromIntegral (min remaining 65536)) writtenPtr nullPtr
        if ok == 0
          then do
            e <- c_GetLastError
            ioError (userError ("WriteFile failed: " <> show e))
          else do
            n <- fromIntegral <$> peek writtenPtr
            if n <= 0
              then ioError (userError "WriteFile wrote 0 bytes")
              else go (p `plusPtr` n) (remaining - n)
  pure (writeAll, ignoreSync (closeHandle h))

-- | Connects to a Windows Named Pipe endpoint, retrying on ERROR_PIPE_BUSY
-- and brief ERROR_FILE_NOT_FOUND gaps while the server replenishes its pool.
openConn :: FilePath -> IO (BS.ByteString -> IO (), IO ())
openConn name = retryBusy (500 :: Int) (50 :: Int)
  where
    retryBusy busyLeft notFoundLeft = do
      eConn <- trySync (openConnOnce name)
      case eConn of
        Right c -> pure c
        Left (ex :: SomeException) ->
          let msg = map toLower (displayException ex)
              isBusy = "busy" `isInfixOf` msg || "231" `isInfixOf` msg
              isNotFound = "cannot find" `isInfixOf` msg || "does not exist" `isInfixOf` msg
          in if busyLeft > 0 && isBusy
               then threadDelay 2000 >> retryBusy (busyLeft - 1) notFoundLeft
               else if notFoundLeft > 0 && isNotFound
                 then threadDelay 2000 >> retryBusy busyLeft (notFoundLeft - 1)
                 else throwIO ex
