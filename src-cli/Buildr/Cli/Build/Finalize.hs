-- |
-- Module      : Buildr.Cli.Build.Finalize
-- Description : Build completion, comparison/no-op reporting, IPC diagnostics, and store log attachment.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Cli.Build.Finalize
  ( BuildRunResult (..)
  , runBuildResultToExitCode
  , finishBuild
  , reportNoOp
  , reportComparison
  , pruneFor
  , reportIpcStats
  , reportIpcStopReport
  , reportIpcStopReportWith
  , attachFailedStoreLogs
  ) where

import Buildr.Caps (TerminalCaps)
import Buildr.Cli.Toolchain (HistoryCtx (hcCabalVersion, hcGhcVersion, hcJobs, hcOptLevel, hcProject))
import Buildr.Compare
  ( BuildSummary (bsOutcome)
  , compareBuilds
  , defaultSummaryPath
  , loadPreviousSummary
  , renderComparison
  , savePreviousSummary
  , summarizeBuild
  )
import Buildr.Error (BuildrError (BuildrConfigError))
import Buildr.Event
  ( BuildCounts (BuildCounts)
  , BuildOutcome (BuildCancelled, BuildFailed, BuildSuccess)
  , Event
  , EventPayload (PayloadBuildDone)
  , EventSource (SrcBuildr)
  , ModuleName (ModuleName)
  , UnitId (UnitId)
  , ValueKind (ValueDerived)
  , mkEvent
  )
import Buildr.Exception (trySync)
import Buildr.Grammar (GlyphSet, asciiFor)
import Buildr.History
  ( HistoryCache
  , HistoryKey (hkCabalVersion, hkGhcVersion, hkJobs, hkModule, hkOptLevel, hkProjectPath, hkUnitId)
  , pruneHistory
  )
import Buildr.Ipc
  ( IpcServerHandle
  , IpcStats (isAccepted, isMalformed, isOutOfOrder, isOversized)
  , IpcStopReport (isrForcedCancels, isrStats, isrWorkerFailures)
  , WorkerExit (..)
  , ipcServerStats
  )
import Buildr.Model
  ( BuildModel (bmStoreLogs, bmUnits)
  , UnitInfo (uiId, uiModules, uiStatus)
  , UnitStatus (UnitFailed)
  , applyEvent
  , attachStoreLog
  , countModulesByStatus
  )
import Buildr.Signal (markModelCancelled)
import Buildr.Terminal.Sanitize (SanitizePolicy (StripAll), sanitize, unSafeText)
import Buildr.Utf8 (readUtf8File)
import Buildr.View (renderNoOpLine)
import Control.Concurrent.MVar (MVar, modifyMVar)
import Control.Monad (foldM, forM_, when)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map (elems, findWithDefault, fromList, lookup, member, toList)
import Data.Text qualified as T (isInfixOf, lines, toLower, unpack)
import Data.Text.IO qualified as TIO (hPutStr, hPutStrLn)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.IO (Handle, hFlush, hPutStrLn, stderr)

-- | Typed outcome of a single build invocation (audit F-05).
-- Callers translate this to process exit codes at the CLI boundary so
-- library/watch orchestration never calls 'exitWith' directly.
data BuildRunResult
  = BuildCompleted !ExitCode
  | BuildRunCancelled
  | BuildInfrastructureFailure !BuildrError
  deriving stock (Eq, Show)

-- | Maps a 'BuildRunResult' to a process 'ExitCode' at the CLI boundary.
runBuildResultToExitCode :: BuildRunResult -> ExitCode
runBuildResultToExitCode = \case
  BuildCompleted ec -> ec
  BuildRunCancelled -> ExitFailure 130
  BuildInfrastructureFailure (BuildrConfigError _) -> ExitFailure 2
  BuildInfrastructureFailure _ -> ExitFailure 1

-- | Closes the build in the model and in the trace: a 'PayloadBuildDone'
-- derived from cancellation or Cabal's real exit code and the model's own
-- module counts (audit F-06).
finishBuild :: (Event -> IO ()) -> MVar BuildModel -> Bool -> ExitCode -> Int64 -> BuildModel -> IO BuildModel
finishBuild logEvent modelVar wasCancelled code wallNs m0 = do
  nowNs <- getMonotonicTimeNSec
  let m = if wasCancelled then markModelCancelled m0 else m0
      counts = countModulesByStatus m
      c k = Map.findWithDefault 0 k counts
      outcome
        | wasCancelled = BuildCancelled
        | otherwise = case code of
            ExitSuccess -> BuildSuccess
            ExitFailure _ -> BuildFailed
      done =
        mkEvent
          0
          (fromIntegral nowNs)
          SrcBuildr
          ValueDerived
          (PayloadBuildDone outcome (BuildCounts (c "done") (c "failed") (c "blocked") (c "not_reached") (c "skipped")) wallNs)
  logEvent done
  modifyMVar modelVar $ \cur ->
    let settled = if wasCancelled then markModelCancelled cur else cur
        next = applyEvent settled done
     in pure (next, next)

-- | No-op build (B3): one line instead of the summary; the build is still
-- stored as the comparison baseline.
reportNoOp :: Handle -> TerminalCaps -> HistoryCtx -> Int64 -> BuildModel -> IO ()
reportNoOp humanH caps hctx wallNs m = do
  path <- defaultSummaryPath
  prev <- loadPreviousSummary path (hcProject hctx)
  let prevFailed = maybe False ((== "failed") . bsOutcome) prev
  TIO.hPutStr humanH (renderNoOpLine caps prevFailed m wallNs)
  hFlush humanH
  savePreviousSummary path (summarizeBuild (hcProject hctx) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) (hcJobs hctx) wallNs m)

-- | Prints the comparison with the previous comparable build of this project,
-- then stores this build as the new baseline. Best-effort: never fails a build.
reportComparison :: Handle -> GlyphSet -> HistoryCtx -> Int64 -> BuildModel -> IO ()
reportComparison humanH glyphs hctx wallNs m = do
  path <- defaultSummaryPath
  let cur = summarizeBuild (hcProject hctx) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) (hcJobs hctx) wallNs m
  prev <- loadPreviousSummary path (hcProject hctx)
  case prev of
    Just p -> TIO.hPutStr humanH (asciiFor glyphs (renderComparison (compareBuilds p cur)))
    Nothing -> TIO.hPutStrLn humanH "vs previous build: none recorded for this project yet"
  hFlush humanH
  savePreviousSummary path cur

-- | History pruning for this build (pending E3): drop this project's and
-- toolchain's entries for modules that no longer exist in a unit this build
-- knows about. Units absent from the model are left alone.
pruneFor :: HistoryCtx -> BuildModel -> HistoryCache -> HistoryCache
pruneFor hctx m = pruneHistory same exists
 where
  same k =
    hkProjectPath k == hcProject hctx
      && hkGhcVersion k == hcGhcVersion hctx
      && hkCabalVersion k == hcCabalVersion hctx
      && hkOptLevel k == hcOptLevel hctx
      && hkJobs k == hcJobs hctx
  exists k = case Map.lookup (UnitId (hkUnitId k)) (bmUnits m) of
    Nothing -> True
    Just u -> Map.member (ModuleName (hkModule k)) (uiModules u)

-- | Surfaces IPC frames that did not become events (audit R-11: no silent loss).
reportIpcStats :: IpcServerHandle -> IO ()
reportIpcStats h = ipcServerStats h >>= reportStats

reportStats :: IpcStats -> IO ()
reportStats st =
  when (isMalformed st > 0 || isOversized st > 0 || isOutOfOrder st > 0) $
    hPutStrLn
      stderr
      ( "buildr: IPC dropped "
          <> show (isMalformed st)
          <> " malformed, "
          <> show (isOversized st)
          <> " oversized, and "
          <> show (isOutOfOrder st)
          <> " out-of-order frame(s); "
          <> show (isAccepted st)
          <> " accepted"
      )

-- | Surfaces IPC shutdown statistics, forced worker cancellations, and worker
-- transport/callback errors to @stderr@ (audit F-03 / F-04).
reportIpcStopReport :: IpcStopReport -> IO ()
reportIpcStopReport = reportIpcStopReportWith False

-- | Variant of 'reportIpcStopReport' that suppresses benign abrupt-disconnect
-- transport errors (e.g., @ECONNRESET@) when the build was intentionally cancelled.
reportIpcStopReportWith :: Bool -> IpcStopReport -> IO ()
reportIpcStopReportWith wasCancelled rep = do
  reportStats (isrStats rep)
  when (isrForcedCancels rep > 0) $
    hPutStrLn
      stderr
      ( "buildr: IPC forcefully cancelled "
          <> show (isrForcedCancels rep)
          <> " hung client worker(s) on shutdown"
      )
  forM_ (isrWorkerFailures rep) $ \case
    WorkerTransportFailed msg
      | wasCancelled && isBenignDisconnect msg -> pure ()
      | otherwise ->
          hPutStrLn stderr ("buildr: IPC transport failure: " <> T.unpack msg)
    WorkerCallbackFailed msg ->
      hPutStrLn stderr ("buildr: IPC callback failure (trace health degraded): " <> T.unpack msg)
    WorkerNormalEof -> pure ()
    WorkerCancelled -> pure ()
 where
  isBenignDisconnect msg =
    let low = T.toLower msg
     in "resource vanished" `T.isInfixOf` low
          || "connection reset" `T.isInfixOf` low
          || "broken pipe" `T.isInfixOf` low

-- | Automatically inspects failed store units and attaches the last 20 lines of their log files (§16).
attachFailedStoreLogs :: BuildModel -> IO BuildModel
attachFailedStoreLogs model = do
  let candidates =
        [ (uiId u, path) -- unit id, the same key PayloadUnitFailed uses (was package name)
        | u <- Map.elems (bmUnits model)
        , case uiStatus u of
            UnitFailed _ (Just _) -> True
            _ -> False
        , Just path <- [case uiStatus u of UnitFailed _ mp -> mp; _ -> Nothing]
        ]
          <> [(pkg, p) | (pkg, (p, [])) <- Map.toList (bmStoreLogs model)]
      uniqueCandidates = Map.toList (Map.fromList candidates)
  foldM
    ( \m (pkg, path) -> do
        exists <- doesFileExist path
        if exists
          then do
            eTxt <- trySync (readUtf8File path)
            case eTxt of
              Right txt ->
                let allLines = map (unSafeText . sanitize StripAll) (T.lines txt)
                    tail20 = reverse (take 20 (reverse allLines))
                 in pure (attachStoreLog pkg path tail20 m)
              Left _ -> pure m
          else pure m
    )
    model
    uniqueCandidates
