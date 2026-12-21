{-# LANGUAGE InterruptibleFFI #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
-- |
-- Module      : Buildr.Ipc
-- Description : IPC transport (Unix domain sockets / Windows Named Pipes) between buildr-ghc wrappers and buildr.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- IPC transport linking buildr-ghc compiler wrappers to the buildr parent process:
--   * Asynchronous server accepting parallel compiler wrapper connections (§8.2).
--   * Streaming newline-delimited JSON Lines event decoding.
--   * POSIX: Unix domain sockets in a private per-session directory (mode 0700).
--     Windows: local-only Named Pipes (@\\\\.\\pipe\\buildr-<session>@),
--     compiled on CI with runtime test verification pending (see README
--     "Platform support").
--   * Bounded framing (audit R-11): frames over 'maxIpcFrameBytes' are
--     discarded without buffering; malformed and version-mismatched frames
--     are counted, not silently dropped ('ipcServerStats').
--   * Per-user private runtime directory (mode 0700) and per-session,
--     unpredictable socket names ('createPrivateSessionDir').
--   * Clean socket/pipe lifecycle with robust file removal and signal-safe teardown.
--   * 100% total stream parsing without partial list indexing (Standard 1.1).
module Buildr.Ipc
  ( -- * Server Types & Lifecycle
    IpcServerHandle
  , WorkerExit (..)
  , IpcStopReport (..)
  , defaultIpcDrainTimeoutUs
  , startIpcServer
  , stopIpcServer
  , stopIpcServerReport
  , stopIpcServerWithTimeout
  , ipcServerStats
  , IpcStats (..)
    -- * Bounded framing (pure)
  , IpcReader (..)
  , emptyIpcReader
  , feedIpcBuffer
  , maxIpcFrameBytes
    -- * Private runtime location
  , createPrivateSessionDir
  , sessionEndpoint
    -- * Client Transport
  , sendIpcEvent
  , IpcClient
  , openIpcClient
  , sendIpcClient
  , closeIpcClient
    -- * Transport Abstraction & Windows Named Pipes (§7, §23)
  , IpcTransportKind (..)
  , resolveIpcPath
  , detectIpcTransport
  ) where

import Buildr.Error (IpcError (..))
import Buildr.Event (Event (..), currentProtocolVersion, decodeEventLine, encodeEventLine)
import Buildr.Exception (ignoreSync, renderException, trySync)
import Control.Concurrent.Async
  ( Async, AsyncCancelled (..), async, asyncWithUnmask, cancel, poll, waitCatch )
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception
  ( bracket, catch, finally, fromException, mask_, onException )
import Control.Monad (filterM, forM_, void, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Timeout (timeout)
import System.FilePath ((</>))
#if defined(mingw32_HOST_OS)
import System.FilePath (takeFileName)
#endif
#if !defined(mingw32_HOST_OS)
import Buildr.Exception (tryIO)
import Control.Exception (toException)
import Control.Monad (unless)
import Data.Word (Word8)
import Numeric (showHex)
import System.Environment (lookupEnv)
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.IO.Error (isAlreadyExistsError)
#endif
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
#if !defined(mingw32_HOST_OS)
import qualified System.Posix.Directory as PosixDir
import System.Posix.Files (fileMode, fileOwner, getSymbolicLinkStatus, intersectFileModes, isDirectory, isSymbolicLink, ownerModes, setFileMode)
import System.Posix.Process (getProcessID)
import System.Posix.User (getRealUserID)
#endif
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC8
import Data.List (isPrefixOf)
import qualified Data.Text as T
import GHC.Generics (Generic)
#if defined(mingw32_HOST_OS)
import Control.Concurrent (threadDelay, yield)
import Control.Exception (SomeException, bracketOnError, displayException, throwIO)
import Data.Bits ((.|.))
import Data.IORef (writeIORef)
import Data.List (isInfixOf)
import Data.Word (Word32)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek, poke)
import System.IO (hClose, hFlush)
import System.Win32.File (closeHandle, gENERIC_WRITE, oPEN_EXISTING)
import System.Win32.NamedPipes
  ( createNamedPipe, pIPE_ACCESS_INBOUND, pIPE_TYPE_BYTE, pIPE_READMODE_BYTE
  , pIPE_REJECT_REMOTE_CLIENTS, pIPE_UNLIMITED_INSTANCES )
import qualified System.Win32.NamedPipes as NP
import System.Win32.Types (HANDLE, getLastError, hANDLEToHandle)
#else
import GHC.Conc (threadWaitRead)
import System.Posix.Types (Fd (..))
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Directory (removeFile)
#endif

-- | Transport mechanism used for IPC communication.
data IpcTransportKind
  = TransportUnixSocket
  | TransportWindowsNamedPipe
  deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON IpcTransportKind
instance Aeson.FromJSON IpcTransportKind

-- | Resolves a base socket/pipe name to a platform-appropriate IPC identifier:
-- on Windows, maps to @\\\\.\\pipe\\buildr-<name>@; on POSIX systems, maps to @/tmp/buildr-<name>.sock@.
resolveIpcPath :: String -> FilePath
resolveIpcPath name =
#if defined(mingw32_HOST_OS)
  "\\\\.\\pipe\\buildr-" <> name
#else
  "/tmp/buildr-" <> name <> ".sock"
#endif

-- | Inspects an IPC path to detect whether it represents a Windows Named Pipe or a Unix domain socket.
detectIpcTransport :: FilePath -> IpcTransportKind
detectIpcTransport p
  | "\\\\.\\pipe\\" `isPrefixOf` p = TransportWindowsNamedPipe
  | otherwise                      = TransportUnixSocket

-- | Structured exit classification for an IPC client worker thread (audit F-04).
data WorkerExit
  = WorkerNormalEof
  | WorkerTransportFailed !T.Text
  | WorkerCallbackFailed !T.Text
  | WorkerCancelled
  deriving stock (Eq, Show)

-- | Summary returned when stopping the IPC server (audit F-03 / F-04).
data IpcStopReport = IpcStopReport
  { isrStats          :: !IpcStats
  , isrWorkerFailures :: ![WorkerExit]
  , isrForcedCancels  :: !Int
  } deriving stock (Eq, Show)

-- | Default bounded drain timeout (2 seconds) waiting for active wrapper
-- connections to reach EOF and finish callbacks on shutdown (audit F-03).
defaultIpcDrainTimeoutUs :: Int
defaultIpcDrainTimeoutUs = 2_000_000

-- | Opaque handle managing the lifecycle of an active IPC server listener.
data IpcServerHandle = IpcServerHandle
  { ishWake       :: !(IO ())          -- ^ wakes the accept loop before cancel (Windows Named Pipes)
  , ishClose      :: !(IO ())          -- ^ closes the listener (transport-specific)
  , ishDrainOne   :: !(Int -> IO (Maybe Conn)) -- ^ accepts a queued connection if ready within timeout (us)
  , ishSpawn      :: !(Conn -> IO ())  -- ^ registers and starts a worker for an accepted connection
  , ishAccept     :: !(Async ())
  , ishWorkers    :: !(MVar (Map Word64 (Async WorkerExit)))
  , ishFailures   :: !(IORef [WorkerExit])
  , ishStats      :: !(IORef IpcStats)
  , ishStopReport :: !(MVar (Maybe IpcStopReport))
  }

-- | Observable counters for frames that did not become events.
data IpcStats = IpcStats
  { isAccepted  :: !Int   -- ^ frames decoded and delivered
  , isMalformed :: !Int   -- ^ frames that were not a valid event (incl. wrong protocol version)
  , isOversized :: !Int   -- ^ frames longer than 'maxIpcFrameBytes', discarded
  , isOutOfOrder :: !Int  -- ^ frames whose seq did not increase on their connection (replay / reorder)
  } deriving stock (Eq, Show)

-- | Snapshot of the server's frame counters.
ipcServerStats :: IpcServerHandle -> IO IpcStats
ipcServerStats = readIORef . ishStats

-- | Upper bound on one newline-delimited frame. The largest legitimate frame
-- is a diagnostic with a long message; 1 MiB is two orders of magnitude above that.
maxIpcFrameBytes :: Int
maxIpcFrameBytes = 1024 * 1024

-- | Incremental, bounded frame reader state.
data IpcReader = IpcReader
  { irPending    :: !BS.ByteString  -- ^ bytes of the current incomplete frame (always <= maxIpcFrameBytes)
  , irDiscarding :: !Bool           -- ^ inside an oversized frame; drop bytes until the next newline
  , irMalformed  :: !Int
  , irOversized  :: !Int
  , irLastSeq    :: !(Maybe Int64)  -- ^ last accepted seq on this connection
  , irOutOfOrder :: !Int
  } deriving stock (Eq, Show)

-- | Ordering policy (audit R-11): sequence numbers are scoped to one
-- connection. Each wrapper process holds one connection ('openIpcClient') and
-- numbers its events 1, 2, 3, ...; the server accepts a frame only if its seq
-- is strictly greater than the last accepted seq on that connection, so a
-- replayed or reordered frame is counted and dropped. There is no global order
-- across wrappers: they are independent GHC processes running in parallel.
emptyIpcReader :: IpcReader
emptyIpcReader = IpcReader BS.empty False 0 0 Nothing 0

-- | Pure framing step: consumes a chunk, returns completed events in order and
-- the next state. Memory held between chunks is bounded by 'maxIpcFrameBytes'.
feedIpcBuffer :: IpcReader -> BS.ByteString -> ([Event], IpcReader)
feedIpcBuffer st0 chunk = go st0 chunk []
  where
    go st bytes acc =
      case BSC8.elemIndex '\n' bytes of
        Nothing
          | irDiscarding st -> (reverse acc, st)
          | BS.length (irPending st) + BS.length bytes > maxIpcFrameBytes ->
              (reverse acc, st { irPending = BS.empty, irDiscarding = True, irOversized = irOversized st + 1 })
          | otherwise -> (reverse acc, st { irPending = irPending st <> bytes })
        Just i ->
          let (lineTail, rest) = (BS.take i bytes, BS.drop (i + 1) bytes)
          in if irDiscarding st
               then go st { irDiscarding = False } rest acc
               else
                 let line = irPending st <> lineTail
                     st' = st { irPending = BS.empty }
                 in if BS.null line
                      then go st' rest acc
                      else if BS.length line > maxIpcFrameBytes
                        then go st' { irOversized = irOversized st' + 1 } rest acc
                        else case decodeEventLine line of
                          Just ev
                            | eventVersion ev /= currentProtocolVersion -> go st' { irMalformed = irMalformed st' + 1 } rest acc
                            | maybe False (eventSeq ev <=) (irLastSeq st') -> go st' { irOutOfOrder = irOutOfOrder st' + 1 } rest acc
                            | otherwise -> go st' { irLastSeq = Just (eventSeq ev) } rest (ev : acc)
                          _ -> go st' { irMalformed = irMalformed st' + 1 } rest acc

-- | Creates a fresh per-session directory inside a per-user private runtime
-- directory and returns it.
--
--   * POSIX: uses @lstat@ ('getSymbolicLinkStatus') both before and after
--     creation so a pre-planted symlink is refused; verifies ownership,
--     directory type, and mode 0700; checks Unix @sun_path@ length (<= 100
--     bytes for macOS 104-byte limit incl. NUL) with a short @/tmp/b-<uid>@
--     fallback; creates the session dir exclusively via POSIX @mkdir(0700)@
--     (retrying on @EEXIST@) using 128-bit @/dev/urandom@ nonces.
--   * Windows: creates a fresh session directory under the temp directory.
createPrivateSessionDir :: IO (Either IpcError FilePath)
createPrivateSessionDir = do
  res <- trySync $ do
#if defined(mingw32_HOST_OS)
    base <- getTemporaryDirectory
    t <- getMonotonicTimeNSec
    let dir = base </> ("buildr-session-" <> show t)
    createDirectoryIfMissing True dir
    pure (Right dir)
#else
    uid <- getRealUserID
    mXdg <- lookupEnv "XDG_RUNTIME_DIR"
    tmp <- getTemporaryDirectory
    let preferred = case mXdg of
          Just x | not (null x) -> x </> "buildr"
          _                     -> tmp </> ("buildr-" <> show uid)
        shortBase = "/tmp/b-" <> show uid
    eBase <- ensurePrivateParent uid preferred
    case eBase of
      Left err -> pure (Left err)
      Right parent0 -> do
        pid <- getProcessID
        createUniqueSessionDir uid parent0 shortBase pid (8 :: Int)
#endif
  case res of
    Left ex -> pure (Left (IpcSocketCreationFailed "<runtime dir>" (renderException ex)))
    Right v -> pure v
#if !defined(mingw32_HOST_OS)
  where
    ensurePrivateParent uid parent = do
      -- Pre-check with lstat so a pre-planted symlink (even dangling) is refused before mkdir.
      preStat <- tryIO (getSymbolicLinkStatus parent)
      case preStat of
        Right st | isSymbolicLink st ->
          pure (Left (IpcSocketCreationFailed parent "runtime directory is a symlink (refused)"))
        Right st | not (isDirectory st) ->
          pure (Left (IpcSocketCreationFailed parent "runtime path is not a directory"))
        _ -> do
          createDirectoryIfMissing True parent
          st <- getSymbolicLinkStatus parent
          if isSymbolicLink st
            then pure (Left (IpcSocketCreationFailed parent "runtime directory is a symlink (refused)"))
            else if not (isDirectory st)
              then pure (Left (IpcSocketCreationFailed parent "runtime path is not a directory"))
              else if fileOwner st /= uid
                then pure (Left (IpcSocketCreationFailed parent "runtime directory is owned by another user"))
                else do
                  unless (fileMode st `intersectFileModes` 0o077 == 0) (setFileMode parent ownerModes)
                  pure (Right parent)
    createUniqueSessionDir _ _ _ _ 0 =
      pure (Left (IpcSocketCreationFailed "<session dir>" "exhausted retries creating unique session directory"))
    createUniqueSessionDir uid parent0 shortBase pid attempts = do
      t <- getMonotonicTimeNSec
      nonce <- sessionNonce pid t
      let candidate = parent0 </> ("s" <> nonce)
      dir <-
        if length (candidate </> "ipc.sock") <= 100
          then pure candidate
          else do
            eShort <- ensurePrivateParent uid shortBase
            case eShort of
              Left _   -> pure candidate
              Right sb -> pure (sb </> ("s" <> take 24 nonce))
      let sockPath = dir </> "ipc.sock"
      if length sockPath > 100
        then pure (Left (IpcSocketCreationFailed sockPath ("Unix socket path exceeds 100 bytes (" <> T.pack (show (length sockPath)) <> ")")))
        else do
          eMk <- tryIO (PosixDir.createDirectory dir ownerModes)
          case eMk of
            Left ex
              | isAlreadyExistsError ex -> createUniqueSessionDir uid parent0 shortBase pid (attempts - 1)
              | otherwise -> pure (Left (IpcSocketCreationFailed dir (renderException (toException ex))))
            Right () -> do
              stDir <- getSymbolicLinkStatus dir
              if isSymbolicLink stDir || not (isDirectory stDir) || fileOwner stDir /= uid
                then pure (Left (IpcSocketCreationFailed dir "session directory failed ownership/symlink verification"))
                else do
                  unless (fileMode stDir `intersectFileModes` 0o077 == 0) (setFileMode dir ownerModes)
                  pure (Right dir)
    sessionNonce pid t = do
      eRand <- trySync (withBinaryFile "/dev/urandom" ReadMode (`BS.hGet` 16))
      let hexBytes :: [Word8] -> String
          hexBytes = concatMap (\b -> let s = showHex b "" in if length s == 1 then '0' : s else s)
      case eRand of
        Right bs | BS.length bs >= 8 -> pure (hexBytes (BS.unpack bs))
        _ -> pure (show pid <> "-" <> show (t `mod` 1000000000000))
#endif

-- ---------------------------------------------------------------------------
-- Transport. Framing, ordering and stats above are shared; only "listen /
-- accept / read" and "connect / write" differ per platform:
--
--   * POSIX: Unix domain socket in the private session directory.
--   * Windows: Named Pipe @\\.\pipe\buildr-<session>@ (audit R-03). Compiles
--     on Windows CI; runtime test verification is pending (see README
--     "Platform support").

-- | One accepted connection: read up to n bytes (empty = end of stream), close.
data Conn = Conn { connRecv :: IO BS.ByteString, connClose :: IO () }

-- | Where this session's wrappers connect: a socket path, or a pipe name.
sessionEndpoint :: FilePath -> FilePath
sessionEndpoint sessDir =
#if defined(mingw32_HOST_OS)
  "\\\\.\\pipe\\buildr-" <> takeFileName sessDir
#else
  sessDir </> "ipc.sock"
#endif

#if defined(mingw32_HOST_OS)
foreign import ccall interruptible "windows.h ConnectNamedPipe"
  c_ConnectNamedPipe :: HANDLE -> Ptr () -> IO Bool

foreign import ccall "windows.h PeekNamedPipe"
  c_PeekNamedPipe :: HANDLE -> Ptr () -> Word32 -> Ptr Word32 -> Ptr Word32 -> Ptr Word32 -> IO CInt

-- | Non-blocking-poll receive for Windows Named Pipes: GHC's synchronous
-- 'BS.hGetSome' on a pipe handle cannot be interrupted by 'cancel' when a
-- client stays open without writing, which deadlocks 'stopIpcServerWithTimeout'.
-- Polling 'PeekNamedPipe' before reading ensures 'threadDelay' stays
-- interruptible and returns 'BS.empty' on broken-pipe EOF.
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

-- | Listener for a Named Pipe using @PIPE_NOWAIT@ (@0x1@) polling for both
-- accept ('ConnectNamedPipe') and read ('PeekNamedPipe'). Avoids blocking
-- Win32 calls that 'cancel' cannot interrupt, so 'stopIpcServerWithTimeout'
-- always returns promptly without dummy wake connections or deadlocks.
listenEndpoint :: FilePath -> IO (IO (), IO (Maybe Conn), Int -> IO (Maybe Conn), IO (), IO ())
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
              535 -> pure (Right True)   -- ERROR_PIPE_CONNECTED: client connected before we polled
              232 -> pure (Right True)   -- ERROR_NO_DATA: client connected & closed before we polled (may have buffered data)
              536 -> pure (Right False)  -- ERROR_PIPE_LISTENING: no client yet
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
        pure (Conn (recvPipe handle_ (BS.hGetSome hdl 4096)) (hClose hdl))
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
      createNamedPipe name pIPE_ACCESS_INBOUND
        (pIPE_TYPE_BYTE .|. pIPE_READMODE_BYTE .|. pIPE_NOWAIT .|. pIPE_REJECT_REMOTE_CLIENTS)
        pIPE_UNLIMITED_INSTANCES 65536 65536 0 Nothing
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
#else
listenEndpoint :: FilePath -> IO (IO (), IO (Maybe Conn), Int -> IO (Maybe Conn), IO (), IO ())
listenEndpoint path = do
  ignoreSync (removeFile path)
  sock <- socket AF_UNIX Stream defaultProtocol
  bind sock (SockAddrUnix path)
  ignoreSync (setFileMode path (ownerModes `intersectFileModes` 0o600))
  listen sock 128
  let waitReady = withFdSocket sock $ \fd -> threadWaitRead (Fd fd)
      acceptOne = do
        (c, _) <- accept sock
        pure (Conn (recv c 4096) (close c))
      drainOne us = do
        mReady <- timeout us waitReady
        case mReady of
          Just () -> do
            eConn <- trySync acceptOne
            pure $ case eConn of
              Right c -> Just c
              Left _  -> Nothing
          Nothing -> pure Nothing
      closeL = do
        ignoreSync (close sock)
        ignoreSync (removeFile path)
  pure (waitReady, Just <$> acceptOne, drainOne, closeL, pure ())

openConn :: FilePath -> IO (BS.ByteString -> IO (), IO ())
openConn path = do
  sock <- socket AF_UNIX Stream defaultProtocol
  connect sock (SockAddrUnix path) `onException` close sock
  pure (sendAll sock, close sock)
#endif

-- | Starts the IPC server for this session's endpoint, dispatching decoded
-- events to a callback.
startIpcServer :: FilePath -> (Event -> IO ()) -> IO (Either IpcError IpcServerHandle)
startIpcServer path onEvent = do
  res <- trySync $ do
    (waitReady, acceptOne, drainOne, closeL, wakeL) <- listenEndpoint path
    stats <- newIORef (IpcStats 0 0 0 0)
    workers <- newMVar Map.empty
    nextId <- newIORef 0
    failures <- newIORef []
    stopRep <- newMVar Nothing
    let spawn = spawnWorker workers nextId failures stats onEvent
    thread <- async (acceptLoop waitReady acceptOne spawn)
    pure (IpcServerHandle wakeL closeL drainOne spawn thread workers failures stats stopRep)
  case res of
    Left ex ->
      pure (Left (IpcSocketCreationFailed path (renderException ex)))
    Right serverHandle ->
      pure (Right serverHandle)

-- | Accepts wrapper connections until cancelled. Every connection gets its
-- own thread: a wrapper holds its connection for its whole GHC run, so
-- serving one at a time would queue a parallel wrapper behind it until its
-- buffer filled and GHC stalled writing output. Workers are registered in
-- @workers@ and record synchronous failures into @failures@ so shutdown can
-- drain active connections cleanly and observe all exceptions (audit F-03/F-04).
spawnWorker
  :: MVar (Map Word64 (Async WorkerExit))
  -> IORef Word64
  -> IORef [WorkerExit]
  -> IORef IpcStats
  -> (Event -> IO ())
  -> Conn
  -> IO ()
spawnWorker workers nextId failures stats onEvent c = do
  wid <- atomicModifyIORef' nextId (\i -> (i + 1, i))
  -- Hold @workers@ across fork and insert so a fast worker's @cleanupWorker@
  -- (@Map.delete wid@) cannot run before registration and leak the 'Async'.
  -- Use '$!' on both insert and delete because 'modifyMVar_' is lazy: without
  -- it the map builds a chain of unevaluated thunks retaining every finished
  -- 'Async' / 'ThreadId' / TSO stack (3.2 GB over 100k connections in B2).
  modifyMVar_ workers $ \m -> do
    w <- asyncWithUnmask (\unmask ->
           unmask (runWorker c) `finally` cleanupWorker wid c)
         `onException` ignoreSync (connClose c)
    pure $! Map.insert wid w m
  where
    runWorker conn =
      (do
        outcome <- readClientStream conn stats emptyIpcReader onEvent
        case outcome of
          WorkerNormalEof -> pure ()
          WorkerCancelled -> pure ()
          _               -> atomicModifyIORef' failures (\fs -> (outcome : fs, ()))
        pure outcome
      ) `catch` (\(_ :: AsyncCancelled) -> pure WorkerCancelled)
    cleanupWorker wid conn = do
      ignoreSync (connClose conn)
      modifyMVar_ workers (\m -> pure $! Map.delete wid m)

acceptLoop :: IO () -> IO (Maybe Conn) -> (Conn -> IO ()) -> IO ()
acceptLoop waitReady acceptOne spawn = loop
  where
    loop = do
      waitReady
      keepGoing <- mask_ $ do
        mConn <- acceptOne
        case mConn of
          Nothing -> pure False
          Just c  -> spawn c >> pure True
      when keepGoing loop

-- | Reads bounded newline-delimited frames from one client connection,
-- distinguishing normal EOF, transport read failures, and callback failures.
readClientStream :: Conn -> IORef IpcStats -> IpcReader -> (Event -> IO ()) -> IO WorkerExit
readClientStream c stats st onEvent = do
  eChunk <- trySync (connRecv c)
  case eChunk of
    Left ex -> pure (WorkerTransportFailed (renderException ex))
    Right chunk -> do
      -- EOF terminates a final unterminated frame, as if a newline had arrived.
      let (evs, st') = feedIpcBuffer st (if BS.null chunk then "\n" else chunk)
      atomicModifyIORef' stats $ \s ->
        ( s { isMalformed  = isMalformed s + irMalformed st' - irMalformed st
            , isOversized  = isOversized s + irOversized st' - irOversized st
            , isOutOfOrder = isOutOfOrder s + irOutOfOrder st' - irOutOfOrder st }
        , () )
      eCb <- trySync $ forM_ evs $ \ev -> do
        onEvent ev
        atomicModifyIORef' stats (\s -> (s { isAccepted = isAccepted s + 1 }, ()))
      case eCb of
        Left ex -> pure (WorkerCallbackFailed (renderException ex))
        Right () ->
          if BS.null chunk
            then pure WorkerNormalEof
            else readClientStream c stats st' onEvent

-- | Gracefully drains active IPC workers up to @drainTimeoutUs@ microseconds
-- before cancelling remaining hung connections (audit F-03 / F-04).
-- Idempotent: repeated calls return the first shutdown report immediately.
stopIpcServerWithTimeout :: Int -> IpcServerHandle -> IO IpcStopReport
stopIpcServerWithTimeout drainTimeoutUs h = modifyMVar (ishStopReport h) $ \case
  Just cached -> pure (Just cached, cached)
  Nothing -> do
    -- Stop accepting new connections first; wake any blocking accept on Windows
    -- before cancelling, then wait for any in-flight spawn to finish.
    ishWake h
    cancel (ishAccept h)
    -- Drain connections already queued in the kernel listen backlog before closing
    -- the listener, so fast short-lived wrappers never lose events on shutdown.
    let drainStepBudget = min 10_000 (max 0 (drainTimeoutUs `div` 5))
        drainBacklog = when (drainStepBudget > 0) $ do
          mConn <- ishDrainOne h drainStepBudget
          case mConn of
            Nothing -> pure ()
            Just c  -> mask_ (ishSpawn h c) >> drainBacklog
    drainBacklog
    ignoreSync (ishClose h)
    ws <- Map.elems <$> readMVar (ishWorkers h)
    mDone <- timeout drainTimeoutUs (mapM waitCatch ws)
    (extraFailures, forced) <- case mDone of
      Just results -> pure (collectUnexpected results, 0)
      Nothing -> do
        stillRunning <- filterM (fmap isNothing . poll) ws
        mapM_ cancel stillRunning
        doneResults <- mapM waitCatch ws
        pure (collectUnexpected doneResults, length stillRunning)
    st <- readIORef (ishStats h)
    recordedFails <- reverse <$> readIORef (ishFailures h)
    let report = IpcStopReport st (recordedFails <> extraFailures) forced
    pure (Just report, report)
  where
    collectUnexpected [] = []
    collectUnexpected (Right _ : rest) = collectUnexpected rest
    collectUnexpected (Left ex : rest) = case fromException ex of
      Just (_ :: AsyncCancelled) -> collectUnexpected rest
      Nothing -> WorkerTransportFailed (renderException ex) : collectUnexpected rest

-- | Stops the IPC server using 'defaultIpcDrainTimeoutUs' and returns the
-- structured shutdown report.
stopIpcServerReport :: IpcServerHandle -> IO IpcStopReport
stopIpcServerReport = stopIpcServerWithTimeout defaultIpcDrainTimeoutUs

-- | Gracefully terminates an IPC server, closing the listener and draining
-- active client connections.
stopIpcServer :: IpcServerHandle -> IO ()
stopIpcServer = void . stopIpcServerReport

-- | Connects, transmits one encoded Event, and disconnects.
sendIpcEvent :: FilePath -> Event -> IO (Either IpcError ())
sendIpcEvent path ev = do
  res <- trySync $ bracket (openConn path) snd $ \(send, _) -> send (encodeEventLine ev)
  case res of
    Left ex ->
      pure (Left (IpcClientConnectionFailed path (renderException ex)))
    Right () ->
      pure (Right ())

-- | A long-lived client connection that numbers its own events.
data IpcClient = IpcClient
  { icSend  :: !(BS.ByteString -> IO ())
  , icClose :: !(IO ())
  , icSeq   :: !(IORef Int64)
  , icPath  :: !FilePath
  }

-- | Opens one connection for the lifetime of a wrapper process.
openIpcClient :: FilePath -> IO (Either IpcError IpcClient)
openIpcClient path = do
  res <- trySync $ do
    (send, cl) <- openConn path
    ref <- newIORef 0
    pure (IpcClient send cl ref path)
  case res of
    Left ex -> pure (Left (IpcClientConnectionFailed path (renderException ex)))
    Right c -> pure (Right c)

-- | Sends an event, overwriting its seq with this connection's next number.
sendIpcClient :: IpcClient -> Event -> IO (Either IpcError ())
sendIpcClient c ev = do
  n <- atomicModifyIORef' (icSeq c) (\k -> (k + 1, k + 1))
  res <- trySync (icSend c (encodeEventLine ev { eventSeq = n }))
  case res of
    Left ex -> pure (Left (IpcClientConnectionFailed (icPath c) (renderException ex)))
    Right () -> pure (Right ())

closeIpcClient :: IpcClient -> IO ()
closeIpcClient c = ignoreSync (icClose c)
