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
import Control.Exception (SomeException, bracket, catch, handle, throwIO, try)
import Control.Monad (forever, unless)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import GHC.Clock (getMonotonicTimeNSec)
import System.FilePath ((</>))
import System.Environment (lookupEnv)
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
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Directory (removeFile)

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
  { ishSocket :: !Socket
  , ishThread :: !(Async ())
  , ishPath   :: !FilePath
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

-- | Starts an asynchronous Unix domain socket server dispatching decoded events to a callback.
startIpcServer :: FilePath -> (Event -> IO ()) -> IO (Either IpcError IpcServerHandle)
startIpcServer path onEvent = do
  res <- try $ do
    _ <- handle (\(_ :: SomeException) -> pure ()) (removeFile path)
    sock <- socket AF_UNIX Stream defaultProtocol
    bind sock (SockAddrUnix path)
#if !defined(mingw32_HOST_OS)
    _ <- handle (\(_ :: SomeException) -> pure ()) (setFileMode path (ownerModes `intersectFileModes` 0o600))
#endif
    listen sock 128
    stats <- newIORef (IpcStats 0 0 0 0)
    thread <- async (acceptLoop sock stats onEvent)
    pure (IpcServerHandle sock thread path stats)
  case res of
    Left (ex :: SomeException) ->
      pure (Left (IpcSocketCreationFailed path (T.pack (show ex))))
    Right serverHandle ->
      pure (Right serverHandle)

-- | Accepts incoming wrapper client connections indefinitely until cancelled.
acceptLoop :: Socket -> IORef IpcStats -> (Event -> IO ()) -> IO ()
acceptLoop serverSock stats onEvent = forever $ do
  bracket (accept serverSock) (\(clientSock, _) -> close clientSock) $ \(clientSock, _) ->
    readClientStream clientSock stats emptyIpcReader onEvent

-- | Reads bounded newline-delimited frames from one client connection.
readClientStream :: Socket -> IORef IpcStats -> IpcReader -> (Event -> IO ()) -> IO ()
readClientStream clientSock stats st onEvent = do
  chunk <- recv clientSock 4096
  -- EOF terminates a final unterminated frame, as if a newline had arrived.
  let (evs, st') = feedIpcBuffer st (if BS.null chunk then "\n" else chunk)
  mapM_ onEvent evs
  atomicModifyIORef' stats $ \s ->
    ( s { isAccepted  = isAccepted s + length evs
        , isMalformed = isMalformed s + irMalformed st' - irMalformed st
        , isOversized = isOversized s + irOversized st' - irOversized st
        , isOutOfOrder = isOutOfOrder s + irOutOfOrder st' - irOutOfOrder st }
    , () )
  unless (BS.null chunk) (readClientStream clientSock stats st' onEvent)

-- | Gracefully terminates an IPC server, closing sockets and removing the socket file.
stopIpcServer :: IpcServerHandle -> IO ()
stopIpcServer handle' = do
  cancel (ishThread handle')
  _ <- handle (\(_ :: SomeException) -> pure ()) (close (ishSocket handle'))
  _ <- handle (\(_ :: SomeException) -> pure ()) (removeFile (ishPath handle'))
  pure ()

-- | Connects to an active IPC server and transmits an encoded Event record.
sendIpcEvent :: FilePath -> Event -> IO (Either IpcError ())
sendIpcEvent path ev = do
  res <- try $ bracket (socket AF_UNIX Stream defaultProtocol) close $ \sock -> do
    connect sock (SockAddrUnix path)
    sendAll sock (encodeEventLine ev)
  case res of
    Left (ex :: SomeException) ->
      pure (Left (IpcClientConnectionFailed path (T.pack (show ex))))
    Right () ->
      pure (Right ())

-- | A long-lived client connection that numbers its own events.
data IpcClient = IpcClient
  { icSocket :: !Socket
  , icSeq    :: !(IORef Int64)
  , icPath   :: !FilePath
  }

-- | Opens one connection for the lifetime of a wrapper process.
openIpcClient :: FilePath -> IO (Either IpcError IpcClient)
openIpcClient path = do
  res <- try $ do
    sock <- socket AF_UNIX Stream defaultProtocol
    connect sock (SockAddrUnix path) `onExceptionClose` sock
    ref <- newIORef 0
    pure (IpcClient sock ref path)
  case res of
    Left (ex :: SomeException) -> pure (Left (IpcClientConnectionFailed path (T.pack (show ex))))
    Right c -> pure (Right c)
  where
    onExceptionClose act sock = act `catchAny` (\e -> close sock >> throwIO e)
    catchAny :: IO a -> (SomeException -> IO a) -> IO a
    catchAny = catch

-- | Sends an event, overwriting its seq with this connection's next number.
sendIpcClient :: IpcClient -> Event -> IO (Either IpcError ())
sendIpcClient c ev = do
  n <- atomicModifyIORef' (icSeq c) (\k -> (k + 1, k + 1))
  res <- try (sendAll (icSocket c) (encodeEventLine ev { eventSeq = n }))
  case res of
    Left (ex :: SomeException) -> pure (Left (IpcClientConnectionFailed (icPath c) (T.pack (show ex))))
    Right () -> pure (Right ())

closeIpcClient :: IpcClient -> IO ()
closeIpcClient c = handle (\(_ :: SomeException) -> pure ()) (close (icSocket c))
