-- |
-- Module      : Buildr.Platform.Ipc
-- Description : Windows Named Pipe IPC transport with overlapped I/O, owner-only ACL, and random nonce ().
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
  ( c_CancelIoEx
  , c_ConnectNamedPipeErr
  , c_CreateEventW
  , c_GetCurrentProcessId
  , c_GetOverlappedResultErr
  , c_GetOverlappedResultNowErr
  , c_PeekNamedPipeErr
  , c_ReadFileErr
  , c_ResetEvent
  , c_SetEvent
  , c_WaitForMultipleObjects
  , c_WaitForSingleObject
  , c_WriteFileErr
  , withOwnerOnlySecurityAttributes
  )
import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, allowInterrupt, bracket, displayException, fromException, onException, throwIO, uninterruptibleMask_)
import Control.Monad (replicateM, unless, when)
import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.Char (toLower)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf)
import Data.Maybe (isJust)
import Data.Word (Word32, Word64)
import Foreign.C.Types (CULong)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (withArray)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, poke, pokeByteOff, sizeOf)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showHex)
import System.Directory (createDirectory, getTemporaryDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeFileName, (</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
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
import System.Win32.NamedPipes qualified as NP
import System.Win32.Types (HANDLE)

-- | One accepted IPC connection: read up to n bytes (empty = EOF), close.
data PlatformConn = PlatformConn
  { pcRecv :: IO BS.ByteString
  , pcClose :: IO ()
  }

-- | Maps a base name to @\\\\.\\pipe\\buildr-<name>@ on Windows.
resolveIpcPath :: String -> FilePath
resolveIpcPath name = "\\\\.\\pipe\\buildr-" <> name

-- | Returns the Named Pipe endpoint derived from a session directory.
sessionEndpoint :: FilePath -> FilePath
sessionEndpoint sessDir = "\\\\.\\pipe\\buildr-" <> takeFileName sessDir

-- | Creates a fresh session directory under the Windows temp directory using
-- process ID, monotonic time, and a 128-bit random nonce.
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
        (r2, _) = uniform g1 :: (Word64, StdGen)
        hex64 x = let s = showHex x "" in replicate (16 - length s) '0' <> s
        name = "buildr-session-" <> show pid <> "-" <> show t <> "-" <> hex64 r1 <> hex64 r2
        dir = base </> name
    eMk <- trySync (createDirectory dir)
    case eMk of
      Right () -> pure (Right dir)
      Left ex
        | maybe False isAlreadyExistsError (fromException ex) ->
            attemptCreate base pid (attempts - 1)
        | otherwise -> throwIO ex

-- | Allocates and zeroes a Win32 @OVERLAPPED@ structure bound to @ev@.
withOverlapped :: HANDLE -> (Ptr () -> IO a) -> IO a
withOverlapped ev action = do
  let ptrSize = sizeOf (nullPtr :: Ptr ())
      ovSize = 3 * ptrSize + 8
      evOff = 2 * ptrSize + 8
  allocaBytes ovSize $ \ov -> do
    fillBytes ov 0 ovSize
    pokeByteOff ov evOff ev
    action ov

-- | Creates a manual-reset, initially non-signalled Win32 event handle.
createManualEvent :: IO HANDLE
createManualEvent = do
  ev <- c_CreateEventW nullPtr 1 0 nullPtr
  if ev == nullPtr
    then ioError (userError "CreateEventW failed")
    else pure ev

-- | Peeks a Named Pipe handle without consuming data, returning
-- @(succeeded, bytesAvailable, lastError)@.
peekPipeStatus :: HANDLE -> IO (Bool, Word32, Word32)
peekPipeStatus handle_ =
  alloca $ \(availPtr :: Ptr CULong) ->
    alloca $ \(errPtr :: Ptr Word32) -> do
      poke availPtr 0
      poke errPtr 0
      ok <- c_PeekNamedPipeErr handle_ availPtr errPtr
      avail <- fromIntegral <$> peek availPtr
      err <- peek errPtr
      pure (ok /= 0, avail, err)

-- | Reads up to 4096 bytes from an overlapped Named Pipe handle with 0% idle
-- CPU while waiting. Cancels pending kernel I/O safely before releasing stack
-- buffers if an async exception interrupts the read.
recvPipe :: HANDLE -> (Word32 -> IO ()) -> IO BS.ByteString
recvPipe handle_ onEmptyFirst =
  bracket createManualEvent (ignoreSync . closeHandle) $ \ev ->
    allocaBytes 4096 $ \buf ->
      alloca $ \(nReadPtr :: Ptr CULong) ->
        alloca $ \(errPtr :: Ptr Word32) ->
          withOverlapped ev $ \ov -> do
            _ <- c_ResetEvent ev
            poke nReadPtr 0
            poke errPtr 0
            ok <- c_ReadFileErr handle_ buf 4096 nReadPtr ov errPtr
            if ok /= 0
              then do
                bs <- readChunk buf nReadPtr
                when (BS.null bs) (onEmptyFirst 0)
                pure bs
              else do
                e <- peek errPtr
                case e of
                  234 -> readChunk buf nReadPtr -- ERROR_MORE_DATA
                  109 -> onEmptyFirst e >> pure BS.empty -- ERROR_BROKEN_PIPE (true EOF)
                  233 -> onEmptyFirst e >> pure BS.empty -- ERROR_PIPE_NOT_CONNECTED (EOF)
                  997 -> waitRead ev buf nReadPtr errPtr ov -- ERROR_IO_PENDING
                  _ -> ioError (userError ("ReadFile failed: " <> show e))
 where
  readChunk buf nReadPtr = do
    n <- fromIntegral <$> peek nReadPtr
    if n > 0
      then BS.packCStringLen (castPtr buf, n)
      else pure BS.empty
  cancelPending ov nReadPtr errPtr = uninterruptibleMask_ $ do
    _ <- c_CancelIoEx handle_ ov
    poke nReadPtr 0
    poke errPtr 0
    _ <- c_GetOverlappedResultErr handle_ ov nReadPtr 1 errPtr
    pure ()
  waitRead ev buf nReadPtr errPtr ov =
    let loop = do
          w <- c_WaitForSingleObject ev 25
          if w == 258 -- WAIT_TIMEOUT: check for AsyncCancelled promptly (<= 25 ms)
            then allowInterrupt >> loop
            else do
              poke nReadPtr 0
              poke errPtr 0
              ok <- c_GetOverlappedResultNowErr handle_ ov nReadPtr 0 errPtr
              if ok /= 0
                then do
                  bs <- readChunk buf nReadPtr
                  when (BS.null bs) (onEmptyFirst 0)
                  pure bs
                else do
                  e <- peek errPtr
                  case e of
                    234 -> readChunk buf nReadPtr -- ERROR_MORE_DATA
                    109 -> onEmptyFirst e >> pure BS.empty -- ERROR_BROKEN_PIPE
                    233 -> onEmptyFirst e >> pure BS.empty -- ERROR_PIPE_NOT_CONNECTED
                    _ -> ioError (userError ("GetOverlappedResult(read) failed: " <> show e))
     in loop `onException` cancelPending ov nReadPtr errPtr

-- | Listener for a Named Pipe using @FILE_FLAG_OVERLAPPED@ + @WaitForMultipleObjects@
-- (0% idle CPU, instant wakeup via manual-reset stop event), a pre-created pool
-- of listening instances (preventing @ERROR_PIPE_BUSY@ under bursts), and an
-- owner-only @SECURITY_ATTRIBUTES@ DACL.
listenEndpoint :: FilePath -> IO (IO (), IO (Maybe PlatformConn), Int -> IO (Maybe PlatformConn), IO (), IO ())
listenEndpoint name = do
  dbg <- isJust <$> lookupEnv "BUILDR_IPC_DEBUG"
  dbgCreated <- newIORef (0 :: Int)
  dbgAcceptTrue <- newIORef (0 :: Int)
  dbgAcceptFalse <- newIORef (0 :: Int)
  dbgAcceptErr <- newIORef (0 :: Int)
  dbgDrainTrue <- newIORef (0 :: Int)
  dbgDrainFalse <- newIORef (0 :: Int)
  dbgDrainErr <- newIORef (0 :: Int)
  dbgClosedL <- newIORef (0 :: Int)
  dbgEmptyFirst <- newIORef ([] :: [(String, Word32, Bool, Word32, Word32)])
  dbgCancelStates <- newIORef ([] :: [(String, Word32, Bool, Word32, Word32)])
  let bump ref = when dbg (atomicModifyIORef' ref (\n -> (n + 1, ())))
      recordEmpty src handle_ e = when dbg $ do
        (pOk, avail, pErr) <- peekPipeStatus handle_
        atomicModifyIORef' dbgEmptyFirst (\xs -> (take 32 ((src, e, pOk, avail, pErr) : xs), ()))
      recordCancel src e pOk avail pErr =
        when dbg (atomicModifyIORef' dbgCancelStates (\xs -> (take 32 ((src, e, pOk, avail, pErr) : xs), ())))
      newInst isFirst = newInstance isFirst <* bump dbgCreated
  stoppingRef <- newIORef False
  stopEvent <- createManualEvent
  acceptEvent <- createManualEvent
  firstH <- newInst True
  restH <- replicateM (poolSize - 1) (newInst False)
  let initialPool = firstH : restH
  pendingRef <- newIORef initialPool
  let waitReady = pure ()
      cancelConnect label handle_ ov = uninterruptibleMask_ $ do
        _ <- c_CancelIoEx handle_ ov
        alloca $ \(nPtr :: Ptr CULong) ->
          alloca $ \(errPtr :: Ptr Word32) -> do
            poke nPtr 0
            poke errPtr 0
            ok <- c_GetOverlappedResultErr handle_ ov nPtr 1 errPtr
            if ok /= 0
              then pure True
              else do
                e <- peek errPtr
                if e == 535 || e == 232 || e == 109 || e == 234
                  then pure True
                  else do
                    (pOk, avail, pErr) <- peekPipeStatus handle_
                    recordCancel label e pOk avail pErr
                    if pOk && avail > 0
                      then do
                        hPutStrLn
                          stderr
                          ( "buildr-ipc: "
                              <> label
                              <> " recovered buffered pipe after cancel (err="
                              <> show e
                              <> ", avail="
                              <> show avail
                              <> ")"
                          )
                        pure True
                      else do
                        when (e /= 995 || (pOk && avail == 0) || (pErr /= 230 && pErr /= 233 && pErr /= 0)) $
                          hPutStrLn
                            stderr
                            ( "buildr-ipc: "
                                <> label
                                <> " cancel saw err="
                                <> show e
                                <> " peekOk="
                                <> show pOk
                                <> " avail="
                                <> show avail
                                <> " peekErr="
                                <> show pErr
                            )
                        pure False
      -- Checks if a handle already has a client (or completed immediately)
      -- without blocking. Returns Right True if connected, Right False
      -- if still listening (cancelled cleanly), or Left on unexpected failure.
      tryConnectNow handle_ =
        withOverlapped acceptEvent $ \ov ->
          alloca $ \(errPtr :: Ptr Word32) -> do
            _ <- c_ResetEvent acceptEvent
            poke errPtr 0
            ok <- c_ConnectNamedPipeErr handle_ ov errPtr
            if ok /= 0
              then pure (Right True)
              else do
                e <- peek errPtr
                case e of
                  535 -> pure (Right True) -- ERROR_PIPE_CONNECTED
                  232 -> pure (Right True) -- ERROR_NO_DATA (client wrote & closed)
                  109 -> pure (Right True) -- ERROR_BROKEN_PIPE (client wrote & closed)
                  997 -> do -- ERROR_IO_PENDING: cancel and check if client sneaked in
                    snuck <- cancelConnect "drain" handle_ ov
                    pure (Right snuck)
                  _ -> do
                    (pOk, avail, pErr) <- peekPipeStatus handle_
                    if pOk && avail > 0
                      then do
                        hPutStrLn
                          stderr
                          ( "buildr-ipc: drain recovered buffered pipe (connectErr="
                              <> show e
                              <> ", avail="
                              <> show avail
                              <> ")"
                          )
                        pure (Right True)
                      else
                        pure
                          ( Left
                              ( userError
                                  ( "ConnectNamedPipe(drain) failed: "
                                      <> show e
                                      <> " (peekOk="
                                      <> show pOk
                                      <> ", avail="
                                      <> show avail
                                      <> ", peekErr="
                                      <> show pErr
                                      <> ")"
                                  )
                              )
                          )
      -- Blocks on a single handle until either a client connects or stopEvent fires.
      awaitConnect handle_ =
        withOverlapped acceptEvent $ \ov ->
          alloca $ \(errPtr :: Ptr Word32) -> do
            _ <- c_ResetEvent acceptEvent
            poke errPtr 0
            ok <- c_ConnectNamedPipeErr handle_ ov errPtr
            if ok /= 0
              then pure (Right True)
              else do
                e <- peek errPtr
                case e of
                  535 -> pure (Right True) -- ERROR_PIPE_CONNECTED
                  232 -> pure (Right True) -- ERROR_NO_DATA
                  109 -> pure (Right True) -- ERROR_BROKEN_PIPE
                  997 -> do -- ERROR_IO_PENDING
                    let waitLoop = do
                          w <- withArray [stopEvent, acceptEvent] $ \arr ->
                            c_WaitForMultipleObjects 2 arr 0 0xFFFFFFFF
                          case w of
                            0 -> do -- stopEvent signalled: cancel pending accept, keep handle if client sneaked in
                              snuck <- cancelConnect "accept" handle_ ov
                              pure (Right snuck)
                            1 -> do -- acceptEvent signalled: client connected
                              alloca $ \(nPtr :: Ptr CULong) -> do
                                poke nPtr 0
                                poke errPtr 0
                                res <- c_GetOverlappedResultNowErr handle_ ov nPtr 0 errPtr
                                if res /= 0
                                  then pure (Right True)
                                  else do
                                    e2 <- peek errPtr
                                    case e2 of
                                      535 -> pure (Right True)
                                      232 -> pure (Right True)
                                      109 -> pure (Right True)
                                      995 -> do
                                        (pOk, avail, pErr) <- peekPipeStatus handle_
                                        if pOk && avail > 0
                                          then pure (Right True)
                                          else do
                                            hPutStrLn
                                              stderr
                                              ( "buildr-ipc: accept aborted (995, peekOk="
                                                  <> show pOk
                                                  <> ", avail="
                                                  <> show avail
                                                  <> ", peekErr="
                                                  <> show pErr
                                                  <> ")"
                                              )
                                            pure (Right False) -- ERROR_OPERATION_ABORTED
                                      _ -> pure (Left (userError ("GetOverlappedResult(accept) failed: " <> show e2)))
                            _ -> do
                              -- Explicitly cancel pending overlapped ConnectNamedPipe before
                              -- withOverlapped frees stack OVERLAPPED memory (R-C01).
                              _ <- cancelConnect "wait-err" handle_ ov
                              pure (Left (userError ("WaitForMultipleObjects failed: " <> show w)))
                    waitLoop `onException` cancelConnect "exc" handle_ ov
                  _ -> pure (Left (userError ("ConnectNamedPipe failed: " <> show e)))
      -- Always enqueue newly created instances into pendingRef, even if stoppingRef
      -- flipped True mid-creation, so drainOne never drops a client that connected
      -- during shutdown (fixes 630/640 and 1550/1600 lost-client race on Windows).
      ensurePool = do
        st <- readIORef stoppingRef
        unless st $ do
          cur <- length <$> readIORef pendingRef
          when (cur < poolSize) $ do
            nextE <- trySync (newInst False)
            case nextE of
              Right nextH -> atomicModifyIORef' pendingRef (\q -> (q <> [nextH], ()))
              Left _ -> pure ()
      wrapAccepted src handle_ = do
        firstRef <- newIORef True
        let onEmpty e = do
              wasFirst <- atomicModifyIORef' firstRef (\b -> (False, b))
              when wasFirst (recordEmpty src handle_ e)
            doRecv = do
              bs <- recvPipe handle_ onEmpty
              unless (BS.null bs) (writeIORef firstRef False)
              pure bs
        pure (PlatformConn doRecv (ignoreSync (closeHandle handle_)))
      acceptOne = acceptOneRetry (0 :: Int)
      acceptOneRetry consecErrs = do
        stopping0 <- readIORef stoppingRef
        if stopping0
          then pure Nothing
          else do
            mH <- atomicModifyIORef' pendingRef $ \case
              [] -> ([], Nothing)
              (h : hs) -> (hs, Just h)
            h <- maybe (newInst False) pure mH
            let requeue = atomicModifyIORef' pendingRef (\q -> (h : q, ()))
            res <- awaitConnect h `onException` requeue
            case res of
              Right True -> do
                bump dbgAcceptTrue
                (ensurePool >> Just <$> wrapAccepted "accept" h) `onException` requeue
              Right False -> do
                bump dbgAcceptFalse
                requeue
                stoppingNow <- readIORef stoppingRef
                if stoppingNow
                  then pure Nothing
                  else acceptOneRetry consecErrs
              Left err -> do
                bump dbgAcceptErr
                hPutStrLn stderr ("buildr-ipc: " <> displayException err)
                ignoreSync (closeHandle h)
                if consecErrs >= 10
                  then pure Nothing
                  else threadDelay (min 200_000 (5_000 * (consecErrs + 1))) >> acceptOneRetry (consecErrs + 1)
      drainOne _ = do
        hs <- atomicModifyIORef' pendingRef (\q -> ([], q))
        drainScan hs
       where
        drainScan [] = pure Nothing
        drainScan (h : rest) = do
          res <- tryConnectNow h
          case res of
            Right True -> do
              bump dbgDrainTrue
              eConn <- trySync (wrapAccepted "drain" h)
              case eConn of
                Right c -> do
                  atomicModifyIORef' pendingRef (\q -> (rest <> q, ()))
                  pure (Just c)
                Left _ -> ignoreSync (closeHandle h) >> drainScan rest
            Right False -> do
              bump dbgDrainFalse
              ignoreSync (closeHandle h)
              drainScan rest
            Left err -> do
              bump dbgDrainErr
              hPutStrLn stderr ("buildr-ipc: drain " <> displayException err)
              ignoreSync (closeHandle h)
              drainScan rest
      wakeL = do
        writeIORef stoppingRef True
        _ <- c_SetEvent stopEvent
        pure ()
      closeL = do
        hs <- atomicModifyIORef' pendingRef (\q -> ([], q))
        when dbg (atomicModifyIORef' dbgClosedL (\n -> (n + length hs, ())))
        mapM_ (ignoreSync . closeHandle) hs
        ignoreSync (closeHandle acceptEvent)
        ignoreSync (closeHandle stopEvent)
        when dbg $ do
          aT <- readIORef dbgAcceptTrue
          dT <- readIORef dbgDrainTrue
          eFs <- readIORef dbgEmptyFirst
          when (aT + dT >= 24 || not (null eFs)) $ do
            cr <- readIORef dbgCreated
            aF <- readIORef dbgAcceptFalse
            aE <- readIORef dbgAcceptErr
            dF <- readIORef dbgDrainFalse
            dE <- readIORef dbgDrainErr
            cL <- readIORef dbgClosedL
            cs <- readIORef dbgCancelStates
            hPutStrLn
              stderr
              ( "buildr-ipc-dbg: created="
                  <> show cr
                  <> " acceptTrue="
                  <> show aT
                  <> " acceptFalse="
                  <> show aF
                  <> " acceptErr="
                  <> show aE
                  <> " drainTrue="
                  <> show dT
                  <> " drainFalse="
                  <> show dF
                  <> " drainErr="
                  <> show dE
                  <> " closedL="
                  <> show cL
                  <> " emptyFirst="
                  <> show (length eFs)
                  <> " emptySample="
                  <> show (take 4 eFs)
                  <> " cancels="
                  <> show (take 4 cs)
              )
  pure (waitReady, acceptOne, drainOne, closeL, wakeL)
 where
  poolSize :: Int
  poolSize = 16
  fILE_FLAG_OVERLAPPED :: Word32
  fILE_FLAG_OVERLAPPED = 0x40000000
  fILE_FLAG_FIRST_PIPE_INSTANCE :: Word32
  fILE_FLAG_FIRST_PIPE_INSTANCE = 0x00080000
  newInstance isFirst =
    withOwnerOnlySecurityAttributes $ \case
      Nothing ->
        ioError (userError "failed to construct owner-only SECURITY_ATTRIBUTES DACL for Named Pipe")
      mSa@(Just _) ->
        let openFlags =
              pIPE_ACCESS_INBOUND
                .|. fILE_FLAG_OVERLAPPED
                .|. (if isFirst then fILE_FLAG_FIRST_PIPE_INSTANCE else 0)
         in createNamedPipe
              name
              openFlags
              (pIPE_TYPE_BYTE .|. pIPE_READMODE_BYTE .|. pIPE_REJECT_REMOTE_CLIENTS)
              pIPE_UNLIMITED_INSTANCES
              65536
              65536
              0
              mSa

openConnOnce :: FilePath -> IO (BS.ByteString -> IO (), IO ())
openConnOnce name = do
  let sqosFlags :: Word32
      sqosFlags = 0x00100000 -- SECURITY_SQOS_PRESENT | SECURITY_ANONYMOUS (R-M14)
  h <- NP.connect name gENERIC_WRITE 0 Nothing oPEN_EXISTING sqosFlags Nothing
  let writeAll bs = BS.useAsCStringLen bs $ \(ptr, len) ->
        go (castPtr ptr) len
      go _ 0 = pure ()
      go p remaining =
        alloca $ \(writtenPtr :: Ptr CULong) ->
          alloca $ \(errPtr :: Ptr Word32) -> do
            poke writtenPtr 0
            poke errPtr 0
            ok <- c_WriteFileErr h p (fromIntegral (min remaining 65536)) writtenPtr nullPtr errPtr
            if ok == 0
              then do
                e <- peek errPtr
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
            isBusy =
              "busy" `isInfixOf` msg
                || "error 231" `isInfixOf` msg
                || "(231)" `isInfixOf` msg
                || "0xe7" `isInfixOf` msg
            isNotFound =
              maybe False isDoesNotExistError (fromException ex)
                || "cannot find" `isInfixOf` msg
                || "does not exist" `isInfixOf` msg
                || "error 2" `isInfixOf` msg
                || "(2)" `isInfixOf` msg
                || "0x2)" `isInfixOf` msg
         in if busyLeft > 0 && isBusy
              then threadDelay 2000 >> retryBusy (busyLeft - 1) notFoundLeft
              else
                if notFoundLeft > 0 && isNotFound
                  then threadDelay 2000 >> retryBusy busyLeft (notFoundLeft - 1)
                  else throwIO ex
