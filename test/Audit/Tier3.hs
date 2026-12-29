{-# LANGUAGE CPP #-}

-- |
-- Module      : Audit.Tier3
-- Description : Regression tests for Tier 3 (D12, R-M17, R-M01, R-H08, R-H09, R-H12, R-M18).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Audit.Tier3
  ( runTier3Tests
  ) where

import Buildr.Cli.Build.Plan (gatedEvent, newPlanGate, openPlanGate, planGateClosed)
import Buildr.Cli.Watch (SnapshotResult (..), applyPathUpdate, scanSourceModTimes, scanSourceSnapshot)
import Buildr.Event
  ( EventPayload (PayloadUnitStarted)
  , EventSource (SrcGhc)
  , UnitId (UnitId)
  , ValueKind (ValueObserved)
  , encodeEventLine
  , mkEvent
  )
import Buildr.Ipc
  ( IpcStats (..)
  , closeIpcClient
  , createPrivateSessionDir
  , emptyIpcReader
  , feedIpcBuffer
  , openIpcClient
  , sendIpcClient
  , sessionEndpoint
  , startIpcServer
  , stopIpcServerReport
  , isrStats
  )
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
#ifndef mingw32_HOST_OS
import System.Posix.Files (createSymbolicLink)
#endif

runTier3Tests :: IO Bool
runTier3Tests = do
  -- D12 / R-M17: Two concurrent threads sharing one IpcClient send 200 ordered frames
  d12Ok <- bracket
    ( do
        eDir <- createPrivateSessionDir
        case eDir of
          Left err -> ioError (userError (show err))
          Right d -> pure d
    )
    removeDirectoryRecursive
    $ \sessDir -> do
      let sock = sessionEndpoint sessDir
      recvRef <- newIORef (0 :: Int)
      eSrv <- startIpcServer sock (\_ -> atomicModifyIORef' recvRef (\n -> (n + 1, ())))
      case eSrv of
        Left _ -> pure False
        Right srv -> do
          eCli <- openIpcClient sock
          case eCli of
            Left _ -> stopIpcServerReport srv >> pure False
            Right cli -> do
              let sendBurst tag = forM_ [1 :: Int .. 100] $ \i ->
                    sendIpcClient cli (mkEvent 0 (fromIntegral i) SrcGhc ValueObserved (PayloadUnitStarted (UnitId (tag <> T.pack (show i)))))
              done1 <- newEmptyMVar
              done2 <- newEmptyMVar
              _ <- forkIO (sendBurst "out-" >> putMVar done1 ())
              _ <- forkIO (sendBurst "err-" >> putMVar done2 ())
              takeMVar done1
              takeMVar done2
              closeIpcClient cli
              rep <- stopIpcServerReport srv
              let st = isrStats rep
              pure (isAccepted st == 200 && isMalformed st == 0 && isOutOfOrder st == 0)

  -- R-M17: feedIpcBuffer handles 1-byte chunks cleanly with reversed chunk accumulator
  let encoded = encodeEventLine (mkEvent 1 10 SrcGhc ValueObserved (PayloadUnitStarted "u1"))
      chunks = [BS.singleton b | b <- BS.unpack encoded]
      (evsChunked, _) =
        foldl'
          ( \(acc, r) ch ->
              let (e, r') = feedIpcBuffer r ch
               in (acc <> e, r')
          )
          ([], emptyIpcReader)
          chunks
      chunkOk = length evsChunked == 1

  -- R-M01: PlanGate holds events and opens strictly once
  gate <- newPlanGate False
  orderRef <- newIORef ([] :: [Int])
  let record i = atomicModifyIORef' orderRef (\xs -> (xs <> [i], ()))
  gatedEvent gate (\_ -> record 1) (mkEvent 1 10 SrcGhc ValueObserved (PayloadUnitStarted "u1"))
  gatedEvent gate (\_ -> record 2) (mkEvent 2 20 SrcGhc ValueObserved (PayloadUnitStarted "u2"))
  closedBefore <- planGateClosed gate
  openPlanGate gate (\_ -> record 99) (record 0)
  openPlanGate gate (\_ -> record 88) (record 77)
  closedAfter <- planGateClosed gate
  ord <- readIORef orderRef
  let gateOk = closedBefore && not closedAfter && ord == [0, 99, 99]

  -- R-H08 & R-H09: Symlink cycle safety and directory delete/add in Watch
  tmp <- getTemporaryDirectory
  watchOk <-
    bracket
      ( do
          let d = tmp </> "buildr-tier3-watch"
          createDirectoryIfMissing True (d </> "sub")
          writeFile (d </> "sub" </> "A.hs") "module A where\n"
          pure d
      )
      removeDirectoryRecursive
      $ \d -> do
#ifndef mingw32_HOST_OS
        createSymbolicLink d (d </> "loop")
#endif
        snap0 <- scanSourceSnapshot d
        mts <- scanSourceModTimes d
        case snap0 of
          SnapshotIncomplete _ -> pure False
          SnapshotComplete m0 -> do
            let hasA = any (\k -> "A.hs" `T.isSuffixOf` T.pack k) (Map.keys m0)
                hasMt = any (\k -> "A.hs" `T.isSuffixOf` T.pack k) (Map.keys mts)
            removeDirectoryRecursive (d </> "sub")
            snap1 <- applyPathUpdate m0 (d </> "sub")
            let cleared = case snap1 of
                  SnapshotComplete m1 -> not (any (\k -> "A.hs" `T.isSuffixOf` T.pack k) (Map.keys m1))
                  SnapshotIncomplete _ -> False
            pure (hasA && hasMt && cleared)

  -- R-H12: POSIX listenEndpoint refuses to unlink a symlink at socket path
#ifndef mingw32_HOST_OS
  symlinkOk <-
    bracket
      ( do
          let d = tmp </> "buildr-tier3-sym"
          createDirectoryIfMissing True d
          pure d
      )
      removeDirectoryRecursive
      $ \d -> do
        let sock = d </> "ipc.sock"
        writeFile (d </> "target") "keep"
        createSymbolicLink (d </> "target") sock
        res <- startIpcServer sock (\_ -> pure ())
        case res of
          Left _ -> pure True
          Right srv -> stopIpcServerReport srv >> pure False
#else
  let symlinkOk = True
#endif

  let checks =
        [ ("D12 concurrent dual-thread sendIpcClient preserves all 200 ordered frames", d12Ok)
        , ("R-M17 1-byte chunked feedIpcBuffer decodes cleanly", chunkOk)
        , ("R-M01 PlanGate opens idempotently once", gateOk)
        , ("R-H08/R-H09 symlink cycle safe + dir delete cleared in watch", watchOk)
        , ("R-H12 listenEndpoint refuses symlink socket path", symlinkOk)
        ]
      failed = [nm | (nm, ok) <- checks, not ok]
  if null failed
    then pure True
    else do
      mapM_ (\nm -> putStrLn ("  FAIL [Tier3]: " <> nm)) failed
      pure False
