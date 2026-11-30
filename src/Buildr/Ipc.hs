{-# LANGUAGE InterruptibleFFI #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}
-- |
-- Module      : Buildr.Ipc
-- Description : IPC transport (Unix domain sockets) between buildr-ghc wrappers and buildr.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- IPC transport linking buildr-ghc compiler wrappers to the buildr parent process:
--   * Asynchronous server accepting parallel compiler wrapper connections (§8.2).
--   * Streaming newline-delimited JSON Lines event decoding.
--   * Unix domain sockets only. Windows Named Pipes are NOT implemented:
--     'detectIpcTransport' only classifies a path. On Windows the wrapper
--     cannot report per-module events (see README "Platform support").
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
  , startIpcServer
  , stopIpcServer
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
import Control.Concurrent.Async (Async, async, cancel)
import Control.Exception (SomeException, bracket, finally, handle, try)
#if !defined(mingw32_HOST_OS)
import Control.Exception (catch, throwIO)
#endif
import Control.Monad (forever, unless)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import GHC.Clock (getMonotonicTimeNSec)
import System.FilePath ((</>))
#if defined(mingw32_HOST_OS)
import System.FilePath (takeFileName)
#endif
#if !defined(mingw32_HOST_OS)
import System.Environment (lookupEnv)
#endif
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory)
#if !defined(mingw32_HOST_OS)
import System.Posix.Files (fileMode, fileOwner, getFileStatus, intersectFileModes, ownerModes, setFileMode)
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
import Data.Bits ((.|.))
import Foreign.Ptr (Ptr, nullPtr)
import System.IO (hClose)
import System.Win32.File (closeHandle, gENERIC_WRITE, oPEN_EXISTING)
import System.Win32.NamedPipes
  ( createNamedPipe, pIPE_ACCESS_INBOUND, pIPE_TYPE_BYTE, pIPE_READMODE_BYTE
  , pIPE_WAIT, pIPE_REJECT_REMOTE_CLIENTS, pIPE_UNLIMITED_INSTANCES )
import qualified System.Win32.NamedPipes as NP
import System.Win32.Types (HANDLE, getLastError, hANDLEToHandle)
#else
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Directory (removeFile)
#endif

-- | Transport mechanism used for IPC communication.
data IpcTransportKind
  = TransportUnixSocket
  | TransportWindowsNamedPipe
  deriving (Eq, Show, Generic)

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

-- | Opaque handle managing the lifecycle of an active IPC server listener.
data IpcServerHandle = IpcServerHandle
  { ishClose  :: !(IO ())          -- ^ closes the listener (transport-specific)
  , ishThread :: !(Async ())
  , ishStats  :: !(IORef IpcStats)
  }

-- | Observable counters for frames that did not become events.
data IpcStats = IpcStats
  { isAccepted  :: !Int   -- ^ frames decoded and delivered
  , isMalformed :: !Int   -- ^ frames that were not a valid event (incl. wrong protocol version)
  , isOversized :: !Int   -- ^ frames longer than 'maxIpcFrameBytes', discarded
  , isOutOfOrder :: !Int  -- ^ frames whose seq did not increase on their connection (replay / reorder)
  } deriving (Eq, Show)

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
  } deriving (Eq, Show)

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
-- directory and returns it. The parent is @$XDG_RUNTIME_DIR/buildr@ when set,
-- else @<tmp>/buildr-<uid>@; it is created with mode 0700 and rejected if it
-- is owned by another user or accessible to group/other. The session name
-- combines PID and a monotonic nanosecond clock, so concurrent sessions never
-- share a socket path.
createPrivateSessionDir :: IO (Either IpcError FilePath)
createPrivateSessionDir = do
  res <- try $ do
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
    let parent = case mXdg of
          Just x | not (null x) -> x </> "buildr"
          _                     -> tmp </> ("buildr-" <> show uid)
    createDirectoryIfMissing True parent
    st <- getFileStatus parent
    if fileOwner st /= uid
      then pure (Left (IpcSocketCreationFailed parent "runtime directory is owned by another user"))
      else do
        unless (fileMode st `intersectFileModes` 0o077 == 0) (setFileMode parent ownerModes)
        pid <- getProcessID
        t <- getMonotonicTimeNSec
        let dir = parent </> ("s" <> show pid <> "-" <> show (t `mod` 1000000000000))
        createDirectoryIfMissing False dir
        setFileMode dir ownerModes
        pure (Right dir)
#endif
  case res of
    Left (ex :: SomeException) -> pure (Left (IpcSocketCreationFailed "<runtime dir>" (T.pack (show ex))))
    Right v -> pure v

-- ---------------------------------------------------------------------------
-- Transport. Framing, ordering and stats above are shared; only "listen /
-- accept / read" and "connect / write" differ per platform:
--
--   * POSIX: Unix domain socket in the private session directory.
--   * Windows: Named Pipe @\\.\pipe\buildr-<session>@ (audit R-03). This
--     branch is compiled only on Windows and has NOT been compiled or run by
--     the maintainers' CI yet; see README "Platform support".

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

-- | Listener for a Named Pipe: each accept creates a fresh pipe instance and
-- waits for one client (ConnectNamedPipe). Inbound only, local clients only.
listenEndpoint :: FilePath -> IO (IO Conn, IO ())
listenEndpoint name = pure (acceptOne, pure ())
  where
    acceptOne = do
      h <- createNamedPipe name pIPE_ACCESS_INBOUND
             (pIPE_TYPE_BYTE .|. pIPE_READMODE_BYTE .|. pIPE_WAIT .|. pIPE_REJECT_REMOTE_CLIENTS)
             pIPE_UNLIMITED_INSTANCES 65536 65536 0 Nothing
      ok <- c_ConnectNamedPipe h nullPtr
      unless ok $ do
        e <- getLastError
        unless (e == 535) (closeHandle h >> ioError (userError ("ConnectNamedPipe failed: " <> show e)))
          -- 535 = ERROR_PIPE_CONNECTED: the client connected before we waited
      hdl <- hANDLEToHandle h
      pure (Conn (BS.hGetSome hdl 4096) (hClose hdl))

openConn :: FilePath -> IO (BS.ByteString -> IO (), IO ())
openConn name = do
  h <- NP.connect name gENERIC_WRITE 0 Nothing oPEN_EXISTING 0 Nothing
  hdl <- hANDLEToHandle h
  pure (BS.hPut hdl, hClose hdl)
#else
listenEndpoint :: FilePath -> IO (IO Conn, IO ())
listenEndpoint path = do
  _ <- handle (\(_ :: SomeException) -> pure ()) (removeFile path)
  sock <- socket AF_UNIX Stream defaultProtocol
  bind sock (SockAddrUnix path)
  _ <- handle (\(_ :: SomeException) -> pure ()) (setFileMode path (ownerModes `intersectFileModes` 0o600))
  listen sock 128
  let acceptOne = do
        (c, _) <- accept sock
        pure (Conn (recv c 4096) (close c))
      closeL = do
        _ <- handle (\(_ :: SomeException) -> pure ()) (close sock)
        handle (\(_ :: SomeException) -> pure ()) (removeFile path)
  pure (acceptOne, closeL)

openConn :: FilePath -> IO (BS.ByteString -> IO (), IO ())
openConn path = do
  sock <- socket AF_UNIX Stream defaultProtocol
  connect sock (SockAddrUnix path) `catch` \(e :: SomeException) -> close sock >> throwIO e
  pure (sendAll sock, close sock)
#endif

-- | Starts the IPC server for this session's endpoint, dispatching decoded
-- events to a callback.
startIpcServer :: FilePath -> (Event -> IO ()) -> IO (Either IpcError IpcServerHandle)
startIpcServer path onEvent = do
  res <- try $ do
    (acceptOne, closeL) <- listenEndpoint path
    stats <- newIORef (IpcStats 0 0 0 0)
    thread <- async (acceptLoop acceptOne stats onEvent)
    pure (IpcServerHandle closeL thread stats)
  case res of
    Left (ex :: SomeException) ->
      pure (Left (IpcSocketCreationFailed path (T.pack (show ex))))
    Right serverHandle ->
      pure (Right serverHandle)

-- | Accepts wrapper connections until cancelled. Every connection gets its
-- own thread: a wrapper holds its connection for its whole GHC run, so
-- serving one at a time would queue a parallel wrapper behind it until its
-- buffer filled and GHC stalled writing output.
acceptLoop :: IO Conn -> IORef IpcStats -> (Event -> IO ()) -> IO ()
acceptLoop acceptOne stats onEvent = do
  workers <- newIORef []
  let serve = forever $ do
        c <- acceptOne
        w <- async (readClientStream c stats emptyIpcReader onEvent `finally` connClose c)
        atomicModifyIORef' workers (\ws -> (w : ws, ()))
  serve `finally` (readIORef workers >>= mapM_ cancel)

-- | Reads bounded newline-delimited frames from one client connection.
readClientStream :: Conn -> IORef IpcStats -> IpcReader -> (Event -> IO ()) -> IO ()
readClientStream c stats st onEvent = do
  chunk <- connRecv c
  -- EOF terminates a final unterminated frame, as if a newline had arrived.
  let (evs, st') = feedIpcBuffer st (if BS.null chunk then "\n" else chunk)
  mapM_ onEvent evs
  atomicModifyIORef' stats $ \s ->
    ( s { isAccepted  = isAccepted s + length evs
        , isMalformed = isMalformed s + irMalformed st' - irMalformed st
        , isOversized = isOversized s + irOversized st' - irOversized st
        , isOutOfOrder = isOutOfOrder s + irOutOfOrder st' - irOutOfOrder st }
    , () )
  unless (BS.null chunk) (readClientStream c stats st' onEvent)

-- | Gracefully terminates an IPC server, closing the listener and connections.
stopIpcServer :: IpcServerHandle -> IO ()
stopIpcServer handle' = do
  cancel (ishThread handle')
  handle (\(_ :: SomeException) -> pure ()) (ishClose handle')

-- | Connects, transmits one encoded Event, and disconnects.
sendIpcEvent :: FilePath -> Event -> IO (Either IpcError ())
sendIpcEvent path ev = do
  res <- try $ bracket (openConn path) snd $ \(send, _) -> send (encodeEventLine ev)
  case res of
    Left (ex :: SomeException) ->
      pure (Left (IpcClientConnectionFailed path (T.pack (show ex))))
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
  res <- try $ do
    (send, cl) <- openConn path
    ref <- newIORef 0
    pure (IpcClient send cl ref path)
  case res of
    Left (ex :: SomeException) -> pure (Left (IpcClientConnectionFailed path (T.pack (show ex))))
    Right c -> pure (Right c)

-- | Sends an event, overwriting its seq with this connection's next number.
sendIpcClient :: IpcClient -> Event -> IO (Either IpcError ())
sendIpcClient c ev = do
  n <- atomicModifyIORef' (icSeq c) (\k -> (k + 1, k + 1))
  res <- try (icSend c (encodeEventLine ev { eventSeq = n }))
  case res of
    Left (ex :: SomeException) -> pure (Left (IpcClientConnectionFailed (icPath c) (T.pack (show ex))))
    Right () -> pure (Right ())

closeIpcClient :: IpcClient -> IO ()
closeIpcClient c = handle (\(_ :: SomeException) -> pure ()) (icClose c)
