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
--   * Asynchronous server accepting parallel compiler wrapper connections.
--   * Streaming newline-delimited JSON Lines event decoding.
--   * POSIX: Unix domain sockets in a private per-session directory (mode 0700).
--     Windows: local-only Named Pipes (@\\\\.\\pipe\\buildr-<session>@),
--     compiled on CI with runtime test verification pending (see README
--     "Platform support").
--   * Bounded framing: frames over 'maxIpcFrameBytes' are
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

    -- * Transport Abstraction & Windows Named Pipes
  , IpcTransportKind (..)
  , resolveIpcPath
  , detectIpcTransport
  ) where

import Buildr.Error (IpcError (..))
import Buildr.Event (Event (..), currentProtocolVersion, decodeEventLine, encodeEventLine)
import Buildr.Exception (ignoreSync, renderException, trySync)
import Buildr.Platform.Ipc
  ( PlatformConn (..)
  , createPrivateSessionDir
  , listenEndpoint
  , openConn
  , resolveIpcPath
  , sessionEndpoint
  )
import Control.Concurrent.Async
  ( Async
  , AsyncCancelled (..)
  , async
  , asyncWithUnmask
  , cancel
  , poll
  , waitCatch
  )
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar, takeMVar, tryTakeMVar, withMVar)
import Control.Exception
  ( bracket
  , catch
  , finally
  , fromException
  , mask_
  , onException
  , uninterruptibleMask_
  )
import Control.Monad (filterM, forM_, void, when)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC8
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Generics (Generic)
import System.Timeout (timeout)

-- | Transport mechanism used for IPC communication.
data IpcTransportKind
  = TransportUnixSocket
  | TransportWindowsNamedPipe
  deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON IpcTransportKind
instance Aeson.FromJSON IpcTransportKind

-- | Inspects an IPC path to detect whether it represents a Windows Named Pipe or a Unix domain socket.
detectIpcTransport :: FilePath -> IpcTransportKind
detectIpcTransport p
  | "\\\\.\\pipe\\" `isPrefixOf` p = TransportWindowsNamedPipe
  | otherwise = TransportUnixSocket

-- | Structured exit classification for an IPC client worker thread.
data WorkerExit
  = WorkerNormalEof
  | WorkerTransportFailed !T.Text
  | WorkerCallbackFailed !T.Text
  | WorkerCancelled
  deriving stock (Eq, Show)

-- | Summary returned when stopping the IPC server.
data IpcStopReport = IpcStopReport
  { isrStats :: !IpcStats
  , isrWorkerFailures :: ![WorkerExit]
  , isrForcedCancels :: !Int
  }
  deriving stock (Eq, Show)

-- | Default bounded drain timeout (2 seconds) waiting for active wrapper
-- connections to reach EOF and finish callbacks on shutdown.
defaultIpcDrainTimeoutUs :: Int
defaultIpcDrainTimeoutUs = 2_000_000

-- | Opaque handle managing the lifecycle of an active IPC server listener.
data IpcServerHandle = IpcServerHandle
  { ishWake :: !(IO ())
  -- ^ wakes the accept loop before cancel (Windows Named Pipes)
  , ishClose :: !(IO ())
  -- ^ closes the listener (transport-specific)
  , ishDrainOne :: !(Int -> IO (Maybe PlatformConn))
  -- ^ accepts a queued connection if ready within timeout (us)
  , ishSpawn :: !(PlatformConn -> IO ())
  -- ^ registers and starts a worker for an accepted connection
  , ishAccept :: !(Async ())
  , ishWorkers :: !(MVar (Map Word64 (Async WorkerExit)))
  , ishFailures :: !(IORef [WorkerExit])
  , ishStats :: !(IORef IpcStats)
  , ishStopReport :: !(MVar (Maybe IpcStopReport))
  }

-- | Observable counters for frames that did not become events.
data IpcStats = IpcStats
  { isAccepted :: !Int
  -- ^ frames decoded and delivered
  , isMalformed :: !Int
  -- ^ frames that were not a valid event (incl. wrong protocol version)
  , isOversized :: !Int
  -- ^ frames longer than 'maxIpcFrameBytes', discarded
  , isOutOfOrder :: !Int
  -- ^ frames whose seq did not increase on their connection (replay / reorder)
  }
  deriving stock (Eq, Show)

-- | Snapshot of the server's frame counters.
ipcServerStats :: IpcServerHandle -> IO IpcStats
ipcServerStats = readIORef . ishStats

-- | Upper bound on one newline-delimited frame. The largest legitimate frame
-- is a diagnostic with a long message; 1 MiB is two orders of magnitude above that.
maxIpcFrameBytes :: Int
maxIpcFrameBytes = 1024 * 1024

-- | Upper bound on concurrent IPC worker threads (R-M17).
maxIpcWorkers :: Int
maxIpcWorkers = 256

-- | Upper bound on retained worker failure entries (R-M17).
maxIpcFailures :: Int
maxIpcFailures = 256

-- | Incremental, bounded frame reader state.
data IpcReader = IpcReader
  { irPendingChunks :: ![BS.ByteString]
  -- ^ reversed chunks of the current incomplete frame (total bytes <= maxIpcFrameBytes)
  , irPendingLen :: !Int
  , irDiscarding :: !Bool
  -- ^ inside an oversized frame; drop bytes until the next newline
  , irMalformed :: !Int
  , irOversized :: !Int
  , irLastSeq :: !(Maybe Int64)
  -- ^ last accepted seq on this connection
  , irOutOfOrder :: !Int
  }
  deriving stock (Eq, Show)

-- | Ordering policy: sequence numbers are scoped to one
-- connection. Each wrapper process holds one connection ('openIpcClient') and
-- numbers its events 1, 2, 3, ...; the server accepts a frame only if its seq
-- is strictly greater than the last accepted seq on that connection, so a
-- replayed or reordered frame is counted and dropped. There is no global order
-- across wrappers: they are independent GHC processes running in parallel.
emptyIpcReader :: IpcReader
emptyIpcReader = IpcReader [] 0 False 0 0 Nothing 0

-- | Pure framing step: consumes a chunk, returns completed events in order and
-- the next state. Memory held between chunks is bounded by 'maxIpcFrameBytes',
-- and chunks accumulate in a reversed list so small writes stay O(n) (R-M17).
feedIpcBuffer :: IpcReader -> BS.ByteString -> ([Event], IpcReader)
feedIpcBuffer st0 chunk = go st0 chunk []
 where
  go st bytes acc =
    case BSC8.elemIndex '\n' bytes of
      Nothing
        | irDiscarding st -> (reverse acc, st)
        | irPendingLen st + BS.length bytes > maxIpcFrameBytes ->
            (reverse acc, st{irPendingChunks = [], irPendingLen = 0, irDiscarding = True, irOversized = irOversized st + 1})
        | BS.null bytes -> (reverse acc, st)
        | otherwise ->
            ( reverse acc
            , st
                { irPendingChunks = bytes : irPendingChunks st
                , irPendingLen = irPendingLen st + BS.length bytes
                }
            )
      Just i ->
        let (lineTail, rest) = (BS.take i bytes, BS.drop (i + 1) bytes)
         in if irDiscarding st
              then go st{irDiscarding = False} rest acc
              else
                let totalLen = irPendingLen st + BS.length lineTail
                    st' = st{irPendingChunks = [], irPendingLen = 0}
                 in if totalLen == 0
                      then go st' rest acc
                      else
                        if totalLen > maxIpcFrameBytes
                          then go st'{irOversized = irOversized st' + 1} rest acc
                          else
                            let line = BS.concat (reverse (lineTail : irPendingChunks st))
                             in case decodeEventLine line of
                                  Just ev
                                    | eventVersion ev /= currentProtocolVersion -> go st'{irMalformed = irMalformed st' + 1} rest acc
                                    | maybe False (eventSeq ev <=) (irLastSeq st') -> go st'{irOutOfOrder = irOutOfOrder st' + 1} rest acc
                                    | otherwise -> go st'{irLastSeq = Just (eventSeq ev)} rest (ev : acc)
                                  _ -> go st'{irMalformed = irMalformed st' + 1} rest acc

-- | Bounded worker-slot semaphore whose uncontended fast path is
-- uninterruptible so @cancel (ishAccept h)@ cannot silently drop an already
-- accepted connection right after @acceptOne@ returns 'Just' (observed on
-- Windows as 630/640 and 1550/1600 with @acceptTrue + drainTrue == nClients@
-- and @emptyFirst == 0@). When all slots are full, waiting stays interruptible.
newtype WorkerSem = WorkerSem (MVar (Int, [MVar ()]))

newWorkerSem :: Int -> IO WorkerSem
newWorkerSem n = WorkerSem <$> newMVar (n, [])

acquireWorkerSlot :: WorkerSem -> IO ()
acquireWorkerSlot (WorkerSem m) = do
  mWait <- uninterruptibleMask_ $ do
    (avail, waiters) <- takeMVar m
    if avail > 0
      then putMVar m (avail - 1, waiters) >> pure Nothing
      else do
        w <- newEmptyMVar
        putMVar m (0, waiters <> [w])
        pure (Just w)
  case mWait of
    Nothing -> pure ()
    Just w ->
      takeMVar w
        `onException` uninterruptibleMask_
          ( do
              (avail, waiters) <- takeMVar m
              -- If releaseWorkerSlot already moved past w and signalled it, return the slot.
              mTok <- tryTakeMVar w
              case mTok of
                Just () ->
                  case waiters of
                    (w' : ws') -> putMVar m (avail, ws') >> putMVar w' ()
                    [] -> putMVar m (avail + 1, [])
                Nothing -> putMVar m (avail, filter (/= w) waiters)
          )

releaseWorkerSlot :: WorkerSem -> IO ()
releaseWorkerSlot (WorkerSem m) = uninterruptibleMask_ (releaseWorkerSlotLocked m)

releaseWorkerSlotLocked :: MVar (Int, [MVar ()]) -> IO ()
releaseWorkerSlotLocked m = do
  (avail, waiters) <- takeMVar m
  case waiters of
    (w : ws) -> putMVar m (avail, ws) >> putMVar w ()
    [] -> putMVar m (avail + 1, [])

-- | Starts the IPC server for this session's endpoint, dispatching decoded
-- events to a callback. Cleans up the listener on setup failure (R-M15).
startIpcServer :: FilePath -> (Event -> IO ()) -> IO (Either IpcError IpcServerHandle)
startIpcServer path onEvent = do
  res <- trySync $ do
    (waitReady, acceptOne, drainOne, closeL, wakeL) <- listenEndpoint path
    ( do
        stats <- newIORef (IpcStats 0 0 0 0)
        workers <- newMVar Map.empty
        sem <- newWorkerSem maxIpcWorkers
        nextId <- newIORef 0
        failures <- newIORef []
        stopRep <- newMVar Nothing
        let spawn = spawnWorker sem workers nextId failures stats onEvent
        thread <- async (acceptLoop waitReady acceptOne spawn)
        pure (IpcServerHandle wakeL closeL drainOne spawn thread workers failures stats stopRep)
      )
      `onException` ignoreSync closeL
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
-- drain active connections cleanly and observe all exceptions.
spawnWorker ::
  WorkerSem ->
  MVar (Map Word64 (Async WorkerExit)) ->
  IORef Word64 ->
  IORef [WorkerExit] ->
  IORef IpcStats ->
  (Event -> IO ()) ->
  PlatformConn ->
  IO ()
spawnWorker sem workers nextId failures stats onEvent c = do
  wid <- atomicModifyIORef' nextId (\i -> (i + 1, i))
  acquireWorkerSlot sem `onException` ignoreSync (pcClose c)
  -- Hold @workers@ across fork and insert so a fast worker's @cleanupWorker@
  -- (@Map.delete wid@) cannot run before registration and leak the 'Async'.
  -- Run under 'uninterruptibleMask_' so @cancel (ishAccept h)@ cannot drop an
  -- already accepted connection while contending on @workers@.
  -- Use '$!' on both insert and delete because 'modifyMVar_' is lazy: without
  -- it the map builds a chain of unevaluated thunks retaining every finished
  -- 'Async' / 'ThreadId' / TSO stack (3.2 GB over 100k connections in B2).
  uninterruptibleMask_
    ( modifyMVar_
        workers
        ( \m -> do
            w <-
              asyncWithUnmask
                ( \unmask ->
                    unmask (runWorker c) `finally` cleanupWorker wid c
                )
                `onException` ignoreSync (pcClose c)
            pure $! Map.insert wid w m
        )
        `onException` releaseWorkerSlot sem
    )
 where
  runWorker conn =
    ( do
        outcome <- readClientStream conn stats emptyIpcReader onEvent
        case outcome of
          WorkerNormalEof -> pure ()
          WorkerCancelled -> pure ()
          _ -> atomicModifyIORef' failures (\fs -> (take maxIpcFailures (outcome : fs), ()))
        pure outcome
    )
      `catch` (\(_ :: AsyncCancelled) -> pure WorkerCancelled)
  cleanupWorker wid conn = uninterruptibleMask_ $ do
    ignoreSync (pcClose conn)
    modifyMVar_ workers (\m -> pure $! Map.delete wid m)
    releaseWorkerSlot sem

acceptLoop :: IO () -> IO (Maybe PlatformConn) -> (PlatformConn -> IO ()) -> IO ()
acceptLoop waitReady acceptOne spawn = loop
 where
  loop = do
    waitReady
    keepGoing <- mask_ $ do
      mConn <- acceptOne
      case mConn of
        Nothing -> pure False
        Just c -> spawn c >> pure True
    when keepGoing loop

-- | Reads bounded newline-delimited frames from one client connection,
-- distinguishing normal EOF, transport read failures, and callback failures.
readClientStream :: PlatformConn -> IORef IpcStats -> IpcReader -> (Event -> IO ()) -> IO WorkerExit
readClientStream c stats st onEvent = do
  eChunk <- trySync (pcRecv c)
  case eChunk of
    Left ex -> pure (WorkerTransportFailed (renderException ex))
    Right chunk -> do
      -- EOF terminates a final unterminated frame, as if a newline had arrived.
      let (evs, st') = feedIpcBuffer st (if BS.null chunk then "\n" else chunk)
      atomicModifyIORef' stats $ \s ->
        ( s
            { isMalformed = isMalformed s + irMalformed st' - irMalformed st
            , isOversized = isOversized s + irOversized st' - irOversized st
            , isOutOfOrder = isOutOfOrder s + irOutOfOrder st' - irOutOfOrder st
            }
        , ()
        )
      eCb <- trySync $ forM_ evs $ \ev -> do
        onEvent ev
        atomicModifyIORef' stats (\s -> (s{isAccepted = isAccepted s + 1}, ()))
      case eCb of
        Left ex -> pure (WorkerCallbackFailed (renderException ex))
        Right () ->
          if BS.null chunk
            then pure WorkerNormalEof
            else readClientStream c stats st' onEvent

-- | Gracefully drains active IPC workers up to @drainTimeoutUs@ microseconds
-- before cancelling remaining hung connections.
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
            Just c -> mask_ (ishSpawn h c) >> drainBacklog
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

-- | A long-lived client connection that numbers its own events safely across
-- concurrent reader threads (D12 / R-M17).
data IpcClient = IpcClient
  { icSend :: !(BS.ByteString -> IO ())
  , icClose :: !(IO ())
  , icSeq :: !(IORef Int64)
  , icLock :: !(MVar ())
  , icPath :: !FilePath
  }

-- | Opens one connection for the lifetime of a wrapper process.
openIpcClient :: FilePath -> IO (Either IpcError IpcClient)
openIpcClient path = do
  res <- trySync $ do
    (send, cl) <- openConn path
    ref <- newIORef 0
    lock <- newMVar ()
    pure (IpcClient send cl ref lock path)
  case res of
    Left ex -> pure (Left (IpcClientConnectionFailed path (renderException ex)))
    Right c -> pure (Right c)

-- | Sends an event, holding 'icLock' across sequence assignment and wire write
-- so concurrent stdout/stderr threads never interleave or reorder frames (D12).
sendIpcClient :: IpcClient -> Event -> IO (Either IpcError ())
sendIpcClient c ev = withMVar (icLock c) $ \_ -> do
  n <- atomicModifyIORef' (icSeq c) (\k -> (k + 1, k + 1))
  res <- trySync (icSend c (encodeEventLine ev{eventSeq = n}))
  case res of
    Left ex -> pure (Left (IpcClientConnectionFailed (icPath c) (renderException ex)))
    Right () -> pure (Right ())

closeIpcClient :: IpcClient -> IO ()
closeIpcClient c = ignoreSync (icClose c)
