-- |
-- Module      : Buildr.Cli.Build
-- Description : Build orchestration.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- @buildr build@: plan + graph discovery, private IPC session, wrapper
-- shims, Cabal child process, live view, summary and history; @buildr watch@.
--
-- Plan, streaming, and finalization helpers live in "Buildr.Cli.Build.Plan",
-- "Buildr.Cli.Build.Stream", and "Buildr.Cli.Build.Finalize" (audit M-03).
module Buildr.Cli.Build
  ( OutputPlan (..)
  , makeOutputPlan
  , BuildRunResult (..)
  , runBuildResultToExitCode
  , runBuild
  , reportIpcStats
  , reportIpcStopReport
  , reportIpcStopReportWith
  , attachFailedStoreLogs
  , discoverLocalUnitGraphs
  , planIsFresh
  , readCabalStdout
  , lookupModule
  , onIpcEvent
  , onIpcEventWithConsole
  , runWatch
  ) where

import Buildr.Caps
  ( TaskbarState (TaskbarClear)
  , TerminalCaps (tcColorDepth, tcGlyphSet)
  , TerminalDimensions (TerminalDimensions)
  , formatOsc9Progress
  )
import Buildr.Cli.Args (BuildOpts (BuildOpts), buildrVersionString, extractCompilerOverride, parseJobSlots, validateTraceTargets)
import Buildr.Cli.Build.Finalize
  ( BuildRunResult (..)
  , attachFailedStoreLogs
  , finishBuild
  , pruneFor
  , reportComparison
  , reportIpcStats
  , reportIpcStopReport
  , reportIpcStopReportWith
  , reportNoOp
  , runBuildResultToExitCode
  )
import Buildr.Cli.Build.Plan
  ( deferredPlanLoader
  , discoverLocalUnitGraphs
  , ensureShim
  , gatedEvent
  , newPlanGate
  , openPlanGate
  , planGateClosed
  , planIsFresh
  , planModTime
  )
import Buildr.Cli.Build.Stream
  ( OutputPlan (..)
  , forwardStderr
  , lookupModule
  , makeOutputPlan
  , onIpcEvent
  , onIpcEventWithConsole
  , readCabalStdout
  , withOptionalTraceSink
  )
import Buildr.Cli.Toolchain
  ( CompilerSupport (..)
  , GhcCapabilities (..)
  , HistoryCtx (hcCabalVersion, hcGhcVersion, hcJobs, hcOptLevel, hcProject)
  , detectHistoryCtx
  , probeGhcCapabilitiesFor
  , resolveCompanionBinary
  )
import Buildr.Cli.Tui
  ( TuiState (tsDimensions)
  , consoleClear
  , consoleNotify
  , defaultTuiState
  , interactiveInputLoop
  , liveRenderLoop
  , newLiveConsole
  )
import Buildr.Cli.Watch
  ( WatchBackend (wbKind)
  , WatchBackendKind (..)
  , WatchBuildResult (..)
  , defaultWatcherConfig
  , runWatchLoopWith
  , scanSourceSnapshot
  , selectWatchBackend
  )
import Buildr.Compare (defaultSummaryPath, savePreviousSummary, summarizeBuild)
import Buildr.Error (BuildrError (BuildrConfigError, BuildrIpcError), describeConfigError, describeError)
import Buildr.Event
  ( ErrorStyle (ErrorClassic, ErrorFriendly)
  , Event (eventSeq, eventTimestamp)
  , EventPayload (PayloadBuildStarted, PayloadPlanReady, PayloadSlotsChanged)
  , EventSource (SrcBuildr, SrcPlan)
  , ModuleName (unModuleName)
  , UnitId (unUnitId)
  , ValueKind (ValueDerived, ValueObserved, ValueReported)
  , encodeEventLine
  , mkEvent
  )
import Buildr.Exception (ignoreSync, tryIO)
import Buildr.Export (renderChromeTrace, renderSarif, renderStepSummary)
import Buildr.Grammar (asciiFor)
import Buildr.History
  ( HistoryKey (HistoryKey)
  , computeUsualTime
  , defaultHistoryPath
  , emptyHistoryCache
  , loadHistoryCache
  , mergeHistoryCaches
  , updateHistoryCache
  )
import Buildr.Ipc (createPrivateSessionDir, sessionEndpoint, startIpcServer, stopIpcServerReport)
import Buildr.Model (applyEvent, foldEvents, initialModel)
import Buildr.Plan (defaultPlanPath, loadPlanJson)
import Buildr.Signal
  ( forwardAbortSignals
  , withProcessGroupSignals
  , withTerminalRestored
  , withWindowResizeHandler
  )
import Buildr.Terminal (detectTerminalCaps, getTerminalDimensions, tolerantInput)
import Buildr.Terminal.Sanitize (SanitizePolicy (SgrOnly, StripAll))
import Buildr.Theme (ColorDepth (DepthMonochrome), getThemeByName, rasikaTheme)
import Buildr.View (ViewMode (ViewLinear, ViewPlain, ViewZen), isNoOpBuild, renderSummaryBlockWithCaps, renderViewWithDimsAndCaps)
import Control.Applicative ((<|>))
import Control.Concurrent (forkIO, getNumCapabilities, killThread)
import Control.Concurrent.Async (Async, async, cancel, wait)
import Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import Control.Exception (bracket)
import Control.Monad (forM_, unless, void, when)
import Data.ByteString qualified as BS (hPut)
import Data.ByteString.Lazy qualified as BSL (writeFile)
import Data.Either (fromRight)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Maybe (fromMaybe, isJust)
import Data.Text qualified as T (isPrefixOf, pack, unpack)
import Data.Text.IO qualified as TIO (appendFile, hPutStr, hPutStrLn)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, exeExtension, findExecutable, removeDirectoryRecursive)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (hFlush, hIsTerminalDevice, stderr, stdin, stdout)
import System.Process
  ( CreateProcess (create_group, env, std_err, std_in, std_out, use_process_jobs)
  , ProcessHandle
  , StdStream (CreatePipe, Inherit)
  , createProcess
  , proc
  , waitForProcess
  )
import System.Timeout (timeout)

-- | Live compilation orchestration: plans, sets up wrapper IPC, and renders progress.
runBuild :: BuildOpts -> IO BuildRunResult
runBuild (BuildOpts viewMode errStyle keepGoing explainHoles jsonSink recordFile sarifFile chromeTraceFile themeNameOpt targets cabalArgs fullSummary) =
  case validateTraceTargets recordFile jsonSink of
    Left cfgErr -> do
      TIO.hPutStrLn stderr (describeConfigError cfgErr)
      hFlush stderr
      pure (BuildInfrastructureFailure (BuildrConfigError cfgErr))
    Right () -> runBuildValidated (BuildOpts viewMode errStyle keepGoing explainHoles jsonSink recordFile sarifFile chromeTraceFile themeNameOpt targets cabalArgs fullSummary)

runBuildValidated :: BuildOpts -> IO BuildRunResult
runBuildValidated (BuildOpts reqViewMode errStyle keepGoing explainHoles jsonSink recordFile sarifFile chromeTraceFile themeNameOpt targets cabalArgs fullSummary) = do
  startNs <- getMonotonicTimeNSec
  outTty <- hIsTerminalDevice stdout
  let nonTtyFallback = not outTty && jsonSink /= Just "-" && reqViewMode /= ViewPlain && reqViewMode /= ViewLinear
      viewMode = if nonTtyFallback then ViewPlain else reqViewMode
  nonTtyNoteRef <- if nonTtyFallback then Just <$> newIORef False else pure Nothing
  let outPlan = makeOutputPlan jsonSink viewMode outTty
      humanH = opHumanHandle outPlan
  let resolvedTheme = case themeNameOpt of
        Just tName -> fromMaybe rasikaTheme (getThemeByName (T.pack tName))
        Nothing -> rasikaTheme

  -- 1. The build plan. If plan.json is provably current (no extra cabal
  --    flags, newer than every .cabal / cabal.project* file) it is read now.
  --    Otherwise there is no separate `cabal build --dry-run` any more: cabal
  --    build itself writes plan.json before compiling, and events are held
  --    until it appears (see 'PlanGate').
  fresh <- if null cabalArgs then planIsFresh defaultPlanPath else pure False
  planBefore <- planModTime defaultPlanPath
  upfront <- if fresh then either (const Nothing) Just <$> loadPlanJson defaultPlanPath else pure Nothing
  let units = fromMaybe [] upfront
  withOptionalTraceSink False recordFile $ \mRecordH ->
    withOptionalTraceSink True jsonSink $ \mJsonH -> do
      capsCount <- getNumCapabilities
      planNs <- getMonotonicTimeNSec
      let planT = fromIntegral planNs :: Int64
          detectedSlots = fromMaybe (max 1 capsCount) (parseJobSlots (cabalArgs <> targets))
          slotsEvent = mkEvent 1 planT SrcBuildr ValueDerived (PayloadSlotsChanged 0 detectedSlots)
          planEvent = mkEvent 1 planT SrcPlan ValueReported (PayloadPlanReady units)
          m0 = foldEvents initialModel ([planEvent | isJust upfront] <> [slotsEvent])

      -- Discover upfront module dependency graph for local units (§8.2, §10, §14)
      graphEvents <- if isJust upfront then discoverLocalUnitGraphs units else pure []
      let m1 = foldEvents m0 graphEvents

      -- Single writer of the trace and JSON sink; seq is stamped in write order.
      traceSeq <- newMVar (0 :: Int64)
      capturedEvsRef <- newIORef ([] :: [Event])
      let logEvent ev0 = modifyMVar_ traceSeq $ \n0 -> do
            let n = n0 + 1
                ev = ev0{eventSeq = n, eventTimestamp = max 0 (eventTimestamp ev0 - fromIntegral startNs)}
                enc = encodeEventLine ev
            mapM_ (\h -> BS.hPut h enc >> hFlush h) mRecordH
            mapM_ (\h -> BS.hPut h enc >> hFlush h) mJsonH
            when (isJust chromeTraceFile) $
              atomicModifyIORef' capturedEvsRef (\xs -> (ev : xs, ()))
            pure n

      modelVar <- newMVar m1
      histPath <- defaultHistoryPath
      initialCache <- loadHistoryCache histPath
      cacheVar <- newMVar emptyHistoryCache

      -- 2. Private per-session IPC runtime directory (audit R-11).
      eSessDir <- createPrivateSessionDir
      case eSessDir of
        Left ipcErr -> do
          TIO.hPutStrLn humanH (describeError (BuildrIpcError ipcErr))
          hFlush humanH
          pure (BuildInfrastructureFailure (BuildrIpcError ipcErr))
        Right sessDir -> do
          hctx <- detectHistoryCtx cabalArgs
          startedNs <- getMonotonicTimeNSec
          logEvent
            ( mkEvent
                0
                (fromIntegral startedNs)
                SrcBuildr
                ValueObserved
                ( PayloadBuildStarted
                    (T.pack buildrVersionString)
                    (hcCabalVersion hctx)
                    (hcGhcVersion hctx)
                    (hcOptLevel hctx)
                    (map T.pack (["--keep-going" | keepGoing] <> targets <> cabalArgs))
                )
            )
          when (isJust upfront) (logEvent planEvent)
          mapM_ logEvent graphEvents
          let sockPath = sessionEndpoint sessDir
              wrapBinDir = takeDirectory sessDir </> "bin"
          reportedIpcRef <- newIORef False
          let reportIpcOnce wasCancelled rep = do
                already <- atomicModifyIORef' reportedIpcRef (\b -> (True, b))
                unless already (reportIpcStopReportWith wasCancelled rep)
              cleanupServer res = do
                case res of
                  Right h -> stopIpcServerReport h >>= reportIpcOnce False
                  Left _ -> pure ()
                ignoreSync (removeDirectoryRecursive sessDir)
          createDirectoryIfMissing True wrapBinDir

          absWrapperPath <- resolveCompanionBinary "buildr-ghc"
          let ghcLink = wrapBinDir </> ("ghc" <> exeExtension)
          ensureShim absWrapperPath ghcLink
          let (mUserGhc, cabalArgsNoW) = extractCompilerOverride cabalArgs
              userHasGhcPkg =
                any
                  ( \a ->
                      a `elem` ["--with-ghc-pkg", "--with-hc-pkg"]
                        || "--with-ghc-pkg=" `T.isPrefixOf` T.pack a
                        || "--with-hc-pkg=" `T.isPrefixOf` T.pack a
                  )
                  cabalArgsNoW
          mRealGhcPath <- case mUserGhc of
            Just p -> do
              mFound <- findExecutable p
              pure (mFound <|> Just p)
            Nothing -> findExecutable "ghc"
          let probeTarget = fromMaybe "ghc" mRealGhcPath
          realGhcEnv <- case mRealGhcPath of
            Just p -> do
              absReal <- canonicalizePath p
              pure [("BUILDR_REAL_GHC", absReal)]
            Nothing -> pure []

          ghcPkgArgs <-
            if userHasGhcPkg
              then pure []
              else do
                mSiblingPkg <- case mRealGhcPath of
                  Just p -> do
                    absReal <- canonicalizePath p
                    let cand = takeDirectory absReal </> ("ghc-pkg" <> exeExtension)
                    exists <- doesFileExist cand
                    pure (if exists then Just cand else Nothing)
                  Nothing -> pure Nothing
                mGhcPkgPath <- case mSiblingPkg of
                  Just s -> pure (Just s)
                  Nothing -> findExecutable "ghc-pkg"
                case mGhcPkgPath of
                  Just pkgPath -> do
                    absPkgPath <- canonicalizePath pkgPath
                    pure ["--with-hc-pkg=" <> absPkgPath]
                  Nothing -> pure []

          caps <- detectTerminalCaps
          let sanPol = if not outTty || tcColorDepth caps == DepthMonochrome then StripAll else SgrOnly
          console <- newLiveConsole humanH
          let usualTime uid mn =
                computeUsualTime
                  (HistoryKey (hcProject hctx) (unUnitId uid) (unModuleName mn) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) (hcJobs hctx))
                  initialCache
          let handler ev = onIpcEventWithConsole sanPol console (tcGlyphSet caps) hctx modelVar cacheVar logEvent explainHoles ev >> consoleNotify console
          gate <- newPlanGate (isJust upfront)
          let gated = gatedEvent gate handler
              openWith us = openPlanGate gate handler $ do
                planNow <- getMonotonicTimeNSec
                let pe = mkEvent 1 (fromIntegral planNow) SrcPlan ValueReported (PayloadPlanReady us)
                ges <- discoverLocalUnitGraphs us
                forM_ (pe : ges) $ \e -> modifyMVar_ modelVar (pure . (`applyEvent` e)) >> logEvent e
              startPlanLoader =
                if isJust upfront
                  then pure Nothing
                  else Just <$> async (deferredPlanLoader planBefore openWith)
              finalizePlan mLoader = do
                mapM_ cancel mLoader
                stillClosed <- planGateClosed gate
                when stillClosed $ do
                  r <- loadPlanJson defaultPlanPath
                  openWith (fromRight [] r)
          bracket (startIpcServer sockPath gated) cleanupServer $ \case
            Left ipcErr -> do
              TIO.hPutStrLn humanH (describeError (BuildrIpcError ipcErr))
              hFlush humanH
              pure (BuildInfrastructureFailure (BuildrIpcError ipcErr))
            Right serverHandle -> do
              isTty <- hIsTerminalDevice stdin
              initDims <- getTerminalDimensions
              tuiVar <- newMVar (defaultTuiState initDims viewMode)

              let live = opLiveTui outPlan
                  withTermRestoredIfLive action =
                    if live
                      then withTerminalRestored isTty action
                      else action
                  withResizeIfLive onResize action =
                    if live
                      then withWindowResizeHandler onResize action
                      else action

              withTermRestoredIfLive
                $ withResizeIfLive
                  ( do
                      d <- getTerminalDimensions
                      modifyMVar_ tuiVar (\s -> pure s{tsDimensions = d})
                  )
                $ do
                  let stopLive = mapM_ (\t -> killThread t >> consoleClear console)
                  bracket
                    ( if live
                        then Just <$> forkIO (liveRenderLoop console usualTime caps resolvedTheme modelVar tuiVar)
                        else pure Nothing
                    )
                    stopLive
                    $ \renderThread ->
                      bracket
                        ( if isTty && live
                            then Just <$> forkIO (interactiveInputLoop console caps tuiVar modelVar)
                            else pure Nothing
                        )
                        (mapM_ killThread)
                        $ \_ -> do
                          ghcCaps <- probeGhcCapabilitiesFor probeTarget
                          let passthroughEnv = case gcSupport ghcCaps of
                                SupportFull -> []
                                SupportDegraded reason -> [("BUILDR_GHC_PASSTHROUGH", "1"), ("BUILDR_GHC_REASON", T.unpack reason)]
                                SupportUnknown reason -> [("BUILDR_GHC_PASSTHROUGH", "1"), ("BUILDR_GHC_REASON", T.unpack reason)]
                          case gcSupport ghcCaps of
                            SupportFull -> pure ()
                            SupportDegraded reason ->
                              TIO.hPutStrLn stderr ("buildr: " <> reason) >> hFlush stderr
                            SupportUnknown reason ->
                              TIO.hPutStrLn stderr ("buildr: " <> reason <> "; running compiler in passthrough mode") >> hFlush stderr
                          curEnv <- getEnvironment
                          let styleName = case errStyle of ErrorFriendly -> "friendly"; ErrorClassic -> "classic"
                              buildrEnv =
                                ("BUILDR_SOCKET", sockPath)
                                  : ("BUILDR_ERROR_STYLE", styleName)
                                  : realGhcEnv
                                    <> passthroughEnv
                                    <> filter ((`notElem` ["BUILDR_ERROR_STYLE", "BUILDR_GHC_PASSTHROUGH", "BUILDR_GHC_REASON", "BUILDR_REAL_GHC"]) . fst) curEnv
                              cabalArgsAll =
                                ["build", "-w", ghcLink]
                                  <> ghcPkgArgs
                                  <> ["--keep-going" | keepGoing]
                                  <> targets
                                  <> cabalArgsNoW
                              cabalProc =
                                (proc "cabal" cabalArgsAll)
                                  { env = Just buildrEnv
                                  , std_in = Inherit
                                  , std_out = CreatePipe
                                  , std_err = if live then CreatePipe else Inherit
                                  , create_group = True
                                  , use_process_jobs = True
                                  }

                          cancelledRef <- newIORef False
                          childDoneRef <- newIORef False
                          let onAbort = writeIORef cancelledRef True

                              awaitBounded wasCancelled act =
                                if wasCancelled
                                  then void (timeout 2_000_000 act)
                                  else act

                              finalizeAndReport :: Maybe (Async ()) -> Async () -> Async () -> ProcessHandle -> IO BuildRunResult
                              finalizeAndReport loader errWorker cabalWorker ph = do
                                eWait <- tryIO (withProcessGroupSignals ph onAbort (waitForProcess ph))
                                (code, wasCancelled) <- case eWait of
                                  Right ec -> do
                                    writeIORef childDoneRef True
                                    c <- readIORef cancelledRef
                                    pure (ec, c)
                                  Left _ -> do
                                    _ <- timeout 2_000_000 (waitForProcess ph)
                                    writeIORef childDoneRef True
                                    pure (ExitFailure 130, True)

                                awaitBounded wasCancelled (wait cabalWorker)
                                when wasCancelled (cancel cabalWorker)
                                finalizePlan loader
                                endNs <- getMonotonicTimeNSec

                                stopIpcServerReport serverHandle >>= reportIpcOnce wasCancelled
                                awaitBounded wasCancelled (wait errWorker)
                                when wasCancelled (cancel errWorker)

                                preDoneModel <- readMVar modelVar
                                deltaCache <- readMVar cacheVar
                                _ <- updateHistoryCache histPath (\disk -> pruneFor hctx preDoneModel (mergeHistoryCaches disk deltaCache))

                                let totalWallNs = fromIntegral (endNs - startNs) :: Int64
                                doneModel <- finishBuild logEvent modelVar wasCancelled code totalWallNs preDoneModel
                                stopLive renderThread
                                when live (TIO.hPutStr humanH (formatOsc9Progress caps TaskbarClear 0))
                                if wasCancelled
                                  then do
                                    TIO.hPutStr humanH (renderSummaryBlockWithCaps caps resolvedTheme doneModel totalWallNs)
                                    sumPath <- defaultSummaryPath
                                    savePreviousSummary sumPath (summarizeBuild (hcProject hctx) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) (hcJobs hctx) totalWallNs doneModel)
                                  else do
                                    when (viewMode == ViewZen) $
                                      if isNoOpBuild doneModel
                                        then reportNoOp humanH caps hctx totalWallNs doneModel
                                        else TIO.hPutStrLn humanH (renderViewWithDimsAndCaps caps resolvedTheme (TerminalDimensions 1 0) ViewZen Nothing doneModel)
                                    unless (viewMode == ViewZen) $
                                      if isNoOpBuild doneModel && not fullSummary
                                        then reportNoOp humanH caps hctx totalWallNs doneModel
                                        else do
                                          summaryModel <- attachFailedStoreLogs doneModel
                                          TIO.hPutStr humanH (renderSummaryBlockWithCaps caps resolvedTheme summaryModel totalWallNs)
                                          reportComparison humanH (tcGlyphSet caps) hctx totalWallNs doneModel
                                hFlush humanH
                                -- Optional M-16 exporters: SARIF 2.1.0, Chrome Trace/Perfetto, $GITHUB_STEP_SUMMARY
                                mapM_
                                  ( \p -> do
                                      _ <- tryIO (createDirectoryIfMissing True (takeDirectory p) >> BSL.writeFile p (renderSarif (T.pack buildrVersionString) doneModel))
                                      pure ()
                                  )
                                  sarifFile
                                mapM_
                                  ( \p -> do
                                      evs <- reverse <$> readIORef capturedEvsRef
                                      _ <- tryIO (createDirectoryIfMissing True (takeDirectory p) >> BSL.writeFile p (renderChromeTrace evs))
                                      pure ()
                                  )
                                  chromeTraceFile
                                mStepSum <- lookupEnv "GITHUB_STEP_SUMMARY"
                                case mStepSum of
                                  Just p | not (null p) -> do
                                    _ <- tryIO (TIO.appendFile p (renderStepSummary doneModel totalWallNs))
                                    pure ()
                                  _ -> pure ()
                                pure (if wasCancelled then BuildRunCancelled else BuildCompleted code)

                              cleanupChild (_, _, _, ph) = do
                                done <- readIORef childDoneRef
                                unless done (forwardAbortSignals ph)

                          bracket (createProcess cabalProc) cleanupChild $ \case
                            (_, Just hOut, mErr, ph) -> do
                              mapM_ tolerantInput (hOut : maybe [] pure mErr)
                              errWorker <- async (mapM_ (forwardStderr sanPol (asciiFor (tcGlyphSet caps)) console) mErr)
                              loader <- startPlanLoader
                              cabalWorker <- async (readCabalStdout sanPol humanH gated hOut viewMode nonTtyNoteRef)
                              finalizeAndReport loader errWorker cabalWorker ph
                            (_, Nothing, mErr, ph) -> do
                              errWorker <- async (mapM_ (forwardStderr sanPol (asciiFor (tcGlyphSet caps)) console) mErr)
                              loader <- startPlanLoader
                              noopWorker <- async (pure ())
                              finalizeAndReport loader errWorker noopWorker ph

-- | Watch mode rebuilding targets continuously on change (§18, audit F-05).
runWatch :: [String] -> IO ()
runWatch targets = do
  putStrLn "=== buildr watch: continuous rebuild mode (default: zen view) ==="
  (backend, mFallbackReason) <- selectWatchBackend "."
  case wbKind backend of
    WatchBackendFsNotify ->
      putStrLn "Watch backend: fsnotify (OS events + content-aware FNV-1a verification)."
    WatchBackendPolling ->
      let reason = maybe "" ("; fallback: " <>) mFallbackReason
       in TIO.hPutStrLn stdout ("Watch backend: polling (200 ms interval" <> reason <> ").")
  putStrLn ("Monitoring workspace files for targets: " <> (if null targets then "all" else unwords targets))
  let opts = BuildOpts ViewZen ErrorClassic True False Nothing Nothing Nothing Nothing Nothing targets [] False
      oneBuild = do
        res <- runBuild opts
        case res of
          BuildCompleted ec -> pure (WatchBuildCompleted ec)
          BuildRunCancelled -> pure WatchBuildCancelled
          BuildInfrastructureFailure err -> do
            TIO.hPutStrLn stderr (describeError err)
            hFlush stderr
            pure (WatchBuildCompleted (ExitFailure 1))
      logMsg msg = TIO.hPutStrLn stdout ("=== " <> msg <> " ===") >> hFlush stdout
  code <- runWatchLoopWith backend defaultWatcherConfig (scanSourceSnapshot ".") oneBuild logMsg
  exitWith code
