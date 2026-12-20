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
-- Split out of "Buildr.Cli" by responsibility (audit R-10).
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

import Buildr.Exception (ignoreSync, trySync)
import Buildr.Terminal.Sanitize (SanitizePolicy (SgrOnly, StripAll), sanitize, sanitizeLine, unSafeText)
import Buildr.Caps
    ( formatOsc9Progress,
      TaskbarState(TaskbarClear),
      TerminalCaps(tcColorDepth, tcGlyphSet),
      TerminalDimensions(TerminalDimensions) )
import Buildr.Cli.Args
    ( buildrVersionString,
      parseJobSlots,
      validateTraceTargets,
      BuildOpts(BuildOpts) )
import Buildr.Cli.Toolchain
    ( HistoryCtx(hcOptLevel, hcJobs, hcProject, hcGhcVersion, hcCabalVersion),
      resolveCompanionBinary,
      detectHistoryCtx )
import Buildr.Cli.Tui
    ( LiveConsole,
      TuiState(tsDimensions),
      defaultTuiState,
      interactiveInputLoop,
      newLiveConsole,
      consoleNotify,
      consolePrintAbove,
      consoleClear,
      liveRenderLoop )
import Buildr.Cli.Watch
    ( WatchBuildResult (..)
    , defaultWatcherConfig
    , runWatchLoop
    , scanSourceSnapshot )
import Buildr.Compare
    ( compareBuilds,
      defaultSummaryPath,
      loadPreviousSummary,
      renderComparison,
      savePreviousSummary,
      summarizeBuild,
      BuildSummary(bsOutcome) )
import Buildr.Error
    ( BuildrError (BuildrConfigError, BuildrIpcError)
    , describeConfigError
    , describeError )
import Buildr.Event
    ( encodeEventLine,
      mkEvent,
      parseCabalLifecycleLine,
      BuildCounts(BuildCounts),
      BuildOutcome(BuildCancelled, BuildFailed, BuildSuccess),
      DiagnosticPayload(diagSpan, diagMessage, diagHints),
      ErrorStyle(ErrorClassic, ErrorFriendly),
      Event(eventTimestamp, eventPayload, eventSeq),
      EventPayload(PayloadDiagnostic, PayloadSlotsChanged,
                   PayloadBuildStarted, PayloadPlanReady, PayloadBuildDone,
                   PayloadGraphKnown, PayloadModuleFinished),
      EventSource(SrcCabal, SrcPlan, SrcBuildr, SrcGraph),
      ModuleName(..),
      PlanUnit(puStyle, puComponent, puId),
      SourceSpan(spanFile),
      UnitId(..),
      UnitStyle(StyleLocal),
      ValueKind(ValueObserved, ValueDerived, ValueReported) )
import Buildr.Grammar ( asciiFor, GlyphSet )
import Buildr.Graph ( discoverUnitGraph )
import Buildr.Hinsight
    ( parseHoleFits, HoleFit(hfType, hfIndex, hfExpr) )
import Buildr.History
    ( computeUsualTime,
      defaultHistoryPath,
      emptyHistoryCache,
      insertTiming,
      loadHistoryCache,
      mergeHistoryCaches,
      pruneHistory,
      updateHistoryCache,
      HistoryCache,
      HistoryKey(HistoryKey, hkProjectPath, hkGhcVersion, hkCabalVersion,
                 hkOptLevel, hkJobs, hkUnitId, hkModule) )
import Buildr.Ipc
    ( createPrivateSessionDir,
      ipcServerStats,
      sessionEndpoint,
      startIpcServer,
      stopIpcServerReport,
      IpcServerHandle,
      IpcStats(isAccepted, isMalformed, isOutOfOrder, isOversized),
      IpcStopReport(isrForcedCancels, isrStats, isrWorkerFailures),
      WorkerExit(..) )
import Buildr.Model
    ( applyEvent,
      attachStoreLog,
      countModulesByStatus,
      foldEvents,
      initialModel,
      BuildModel(bmUnits, bmStoreLogs),
      ModuleInfo(miStatus),
      ModuleStatus(ModDone),
      UnitInfo(uiModules, uiStatus, uiId),
      UnitStatus(UnitFailed) )
import Buildr.Plan
    ( defaultPlanPath,
      loadPlanJson,
      loadLocalPackageDirs,
      parseHsSourceDirs )
import Buildr.Signal
    ( forwardAbortSignals,
      markModelCancelled,
      withProcessGroupSignals,
      withTerminalRestored,
      withWindowResizeHandler )
import Buildr.Terminal
    ( detectTerminalCaps, getTerminalDimensions, tolerantInput )
import Buildr.Theme ( ColorDepth(DepthMonochrome), getThemeByName, rasikaTheme )
import Buildr.Utf8 ( readUtf8File )
import Buildr.View
    ( ViewMode(ViewZen, ViewPlain, ViewLinear),
      isNoOpBuild,
      renderNoOpLine,
      renderSummaryBlockWithCaps,
      renderViewWithDimsAndCaps )
import Control.Concurrent
    ( killThread, threadDelay, forkIO, getNumCapabilities )
import Control.Concurrent.Async ( Async, async, cancel, wait )
import Control.Concurrent.MVar
    ( MVar, modifyMVar, modifyMVar_, newMVar, readMVar )
import Control.Exception
    ( IOException, bracket, try, catch )
import Control.Monad ( when, forM_, filterM, foldM, unless )
import Data.IORef ( IORef, atomicModifyIORef', newIORef, readIORef, writeIORef )
import Data.Int ( Int64 )
import Data.Maybe ( fromMaybe, isJust )
import Data.Text ( Text )
import Data.Time ( UTCTime )
import GHC.Clock ( getMonotonicTimeNSec )
import System.Timeout ( timeout )
import System.Directory
    ( canonicalizePath,
      createDirectoryIfMissing,
      doesDirectoryExist,
      doesFileExist,
      exeExtension,
      findExecutable,
      getModificationTime,
      listDirectory,
      removeDirectoryRecursive,
      renamePath )
#if defined(mingw32_HOST_OS)
import Control.Exception ( onException )
import System.Directory ( copyFile, getFileSize, removeFile )
#else
import System.Directory ( createFileLink, getSymbolicLinkTarget )
#endif
import System.Environment ( getEnvironment )
import System.Exit ( ExitCode(..), exitWith )
import System.FilePath
    ( takeDirectory, (</>), takeExtension, takeFileName )
import System.IO
    ( BufferMode(LineBuffering),
      Handle,
      IOMode(WriteMode),
      stdout,
      stdin,
      hFlush,
      hIsEOF,
      hIsTerminalDevice,
      hPutStrLn,
      hSetBuffering,
      stderr,
      withBinaryFile )
import System.Process
    ( createProcess,
      proc,
      waitForProcess,
      CreateProcess(use_process_jobs, env, std_in, std_out, std_err,
                    create_group),
      ProcessHandle,
      StdStream(Inherit, CreatePipe) )
import qualified Data.ByteString as BS ( hPut )
import qualified Data.ByteString.Char8 as BSC8 ()
import qualified Data.Map.Strict as Map
    ( elems, lookup, member, toList, findWithDefault, fromList )
import qualified Data.Set as Set
import qualified Data.Text as T
    ( drop, isInfixOf, isPrefixOf, lines, null, pack, strip, toLower, unlines, unpack )
import qualified Data.Text.IO as TIO ( hGetLine, hPutStr, hPutStrLn )

-- | Output routing plan computed once per build invocation (audit F-01).
-- When @--json -@ is active, live TUI is disabled and all human-facing output
-- (diagnostics, summaries, comparisons, cancellation, errors) routes to
-- 'stderr' so 'stdout' remains strictly Event Protocol v1 JSONL.
data OutputPlan = OutputPlan
  { opJsonStdout  :: !Bool
  , opHumanHandle :: !Handle
  , opLiveTui     :: !Bool
  } deriving (Eq, Show)

-- | Purely computes how JSONL events, human diagnostics/summaries, and the
-- live TUI frame are routed for the given @--json@ sink, 'ViewMode', and
-- @stdout@ TTY status.
makeOutputPlan :: Maybe FilePath -> ViewMode -> Bool -> OutputPlan
makeOutputPlan jsonSink mode stdoutIsTty =
  let isJsonStdout = jsonSink == Just "-"
      canLive      = stdoutIsTty && not isJsonStdout && mode /= ViewPlain
  in OutputPlan
       { opJsonStdout  = isJsonStdout
       , opHumanHandle = if isJsonStdout then stderr else stdout
       , opLiveTui     = canLive
       }

-- | Opens an optional trace/JSON sink once in 'WriteMode' (or reuses 'stdout'
-- when @allowStdout@ is 'True' and the path is @\"-\"@) so each build emits a
-- single self-contained stream with @seq = 1..N@ (audit F-02).
withOptionalTraceSink :: Bool -> Maybe FilePath -> (Maybe Handle -> IO a) -> IO a
withOptionalTraceSink _ Nothing action = action Nothing
withOptionalTraceSink True (Just "-") action = action (Just stdout)
withOptionalTraceSink _ (Just path) action = do
  createDirectoryIfMissing True (takeDirectory path)
  withBinaryFile path WriteMode $ \h -> do
    hSetBuffering h LineBuffering
    action (Just h)

-- | Typed outcome of a single build invocation (audit F-05).
-- Callers translate this to process exit codes at the CLI boundary so
-- library/watch orchestration never calls 'exitWith' directly.
data BuildRunResult
  = BuildCompleted !ExitCode
  | BuildRunCancelled
  | BuildInfrastructureFailure !BuildrError
  deriving (Eq, Show)

-- | Maps a 'BuildRunResult' to a process 'ExitCode' at the CLI boundary.
runBuildResultToExitCode :: BuildRunResult -> ExitCode
runBuildResultToExitCode = \case
  BuildCompleted ec -> ec
  BuildRunCancelled -> ExitFailure 130
  BuildInfrastructureFailure (BuildrConfigError _) -> ExitFailure 2
  BuildInfrastructureFailure _ -> ExitFailure 1

-- | Live compilation orchestration: plans, sets up wrapper IPC, and renders progress.
runBuild :: BuildOpts -> IO BuildRunResult
runBuild (BuildOpts viewMode errStyle keepGoing explainHoles jsonSink recordFile themeNameOpt targets cabalArgs fullSummary) =
  case validateTraceTargets recordFile jsonSink of
    Left cfgErr -> do
      TIO.hPutStrLn stderr (describeConfigError cfgErr)
      hFlush stderr
      pure (BuildInfrastructureFailure (BuildrConfigError cfgErr))
    Right () -> runBuildValidated (BuildOpts viewMode errStyle keepGoing explainHoles jsonSink recordFile themeNameOpt targets cabalArgs fullSummary)

runBuildValidated :: BuildOpts -> IO BuildRunResult
runBuildValidated (BuildOpts reqViewMode errStyle keepGoing explainHoles jsonSink recordFile themeNameOpt targets cabalArgs fullSummary) = do
  startNs <- getMonotonicTimeNSec
  outTty <- hIsTerminalDevice stdout
  let nonTtyFallback = not outTty && jsonSink /= Just "-" && reqViewMode /= ViewPlain && reqViewMode /= ViewLinear
      viewMode = if nonTtyFallback then ViewPlain else reqViewMode
  nonTtyNoteRef <- if nonTtyFallback then Just <$> newIORef False else pure Nothing
  let outPlan = makeOutputPlan jsonSink viewMode outTty
      humanH  = opHumanHandle outPlan
  let resolvedTheme = case themeNameOpt of
        Just tName -> fromMaybe rasikaTheme (getThemeByName (T.pack tName))
        Nothing    -> rasikaTheme

  -- 1. The build plan. If plan.json is provably current (no extra cabal
  --    flags, newer than every .cabal / cabal.project* file) it is read now.
  --    Otherwise there is no separate `cabal build --dry-run` any more: cabal
  --    build itself writes plan.json before compiling (measured: 1.0 s vs
  --    first module at 1.3 s on a clean tree), and events are held until it
  --    appears (see 'PlanGate'). This removed ~0.9 s from clean builds.
  fresh <- if null cabalArgs then planIsFresh defaultPlanPath else pure False
  planBefore <- planModTime defaultPlanPath
  upfront <- if fresh then either (const Nothing) Just <$> loadPlanJson defaultPlanPath else pure Nothing
  let units = fromMaybe [] upfront
  withOptionalTraceSink False recordFile $ \mRecordH ->
    withOptionalTraceSink True jsonSink $ \mJsonH -> do
          capsCount <- getNumCapabilities
          planNs <- getMonotonicTimeNSec
          -- Real timestamps on the same monotonic clock as every later event,
          -- so a recorded trace replays with true timing (was t=0).
          let planT = fromIntegral planNs :: Int64
              detectedSlots = fromMaybe (max 1 capsCount) (parseJobSlots (cabalArgs <> targets))
              slotsEvent = mkEvent 1 planT SrcBuildr ValueDerived (PayloadSlotsChanged 0 detectedSlots)
              planEvent = mkEvent 1 planT SrcPlan ValueReported (PayloadPlanReady units)
              m0 = foldEvents initialModel ([ planEvent | isJust upfront ] <> [slotsEvent])

          -- Discover upfront module dependency graph for local units (§8.2, §10, §14)
          graphEvents <- if isJust upfront then discoverLocalUnitGraphs units else pure []
          let m1 = foldEvents m0 graphEvents

          -- The single writer of the trace and JSON sink. Spec §2: `seq` is
          -- monotonically increasing from 1 in the stream, so it is stamped
          -- here, in write order (wrapper numbering is per-connection
          -- transport detail, see Buildr.Ipc).
          traceSeq <- newMVar (0 :: Int64)
          let logEvent ev0 = modifyMVar_ traceSeq $ \n0 -> do
                let n = n0 + 1
                    -- spec §2: t is nanoseconds since build invocation
                    ev = ev0 { eventSeq = n, eventTimestamp = max 0 (eventTimestamp ev0 - fromIntegral startNs) }
                    enc = encodeEventLine ev   -- already newline-terminated
                mapM_ (\h -> BS.hPut h enc >> hFlush h) mRecordH
                mapM_ (\h -> BS.hPut h enc >> hFlush h) mJsonH
                pure n

          modelVar <- newMVar m1

          -- Setup persistent history: keep read baseline for estimates and a
          -- separate delta cache so concurrent builds merge without clobbering.
          histPath <- defaultHistoryPath
          initialCache <- loadHistoryCache histPath
          cacheVar <- newMVar emptyHistoryCache

          -- 2. Setup IPC socket and wrapper directory in a private, per-session
          --    runtime directory (audit R-11): no fixed shared /tmp path, so
          --    concurrent sessions cannot collide or hijack each other's socket.
          eSessDir <- createPrivateSessionDir
          case eSessDir of
            Left ipcErr -> do
              TIO.hPutStrLn humanH (describeError (BuildrIpcError ipcErr))
              hFlush humanH
              pure (BuildInfrastructureFailure (BuildrIpcError ipcErr))
            Right sessDir -> do
              hctx <- detectHistoryCtx cabalArgs
              -- spec §3.1: every stream opens with BuildStarted (real versions)
              startedNs <- getMonotonicTimeNSec
              logEvent (mkEvent 0 (fromIntegral startedNs) SrcBuildr ValueObserved
                          (PayloadBuildStarted (T.pack buildrVersionString) (hcCabalVersion hctx) (hcGhcVersion hctx)
                             (hcOptLevel hctx) (map T.pack ([ "--keep-going" | keepGoing ] <> targets <> cabalArgs))))
              when (isJust upfront) (logEvent planEvent)
              mapM_ logEvent graphEvents
              -- The socket is per session; the ghc shim is per user and stable.
              -- Cabal records the -w path in its configuration, so a fresh path on
              -- every run made it reconfigure every local package every time.
              let sockPath = sessionEndpoint sessDir   -- socket path, or pipe name on Windows
                  wrapBinDir = takeDirectory sessDir </> "bin"
              reportedIpcRef <- newIORef False
              let reportIpcOnce wasCancelled rep = do
                    already <- atomicModifyIORef' reportedIpcRef (\b -> (True, b))
                    unless already (reportIpcStopReportWith wasCancelled rep)
                  cleanupServer res = do
                    case res of
                      Right h -> stopIpcServerReport h >>= reportIpcOnce False
                      Left _  -> pure ()
                    ignoreSync (removeDirectoryRecursive sessDir)
              createDirectoryIfMissing True wrapBinDir

              -- Locate buildr-ghc with canonical absolute path
              absWrapperPath <- resolveCompanionBinary "buildr-ghc"

              let ghcLink = wrapBinDir </> ("ghc" <> exeExtension)
              ensureShim absWrapperPath ghcLink

              -- Also expose real ghc-pkg next to the shim if available
              mGhcPkgPath <- findExecutable "ghc-pkg"
              case mGhcPkgPath of
                Just pkgPath -> do
                  absPkgPath <- canonicalizePath pkgPath
                  ensureShim absPkgPath (wrapBinDir </> ("ghc-pkg" <> exeExtension))
                Nothing -> pure ()

              caps <- detectTerminalCaps
              let sanPol = if not outTty || tcColorDepth caps == DepthMonochrome then StripAll else SgrOnly
              console <- newLiveConsole humanH
              -- typical (median) time per module from this project's history, same toolchain
              let usualTime uid mn = computeUsualTime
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
                  startPlanLoader = if isJust upfront then pure Nothing
                                    else Just <$> async (deferredPlanLoader planBefore openWith)
                  finalizePlan mLoader = do
                    mapM_ cancel mLoader
                    stillClosed <- planGateClosed gate
                    when stillClosed $ do
                      r <- loadPlanJson defaultPlanPath
                      openWith (either (const []) id r)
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
                      -- setupTerminal/restoreTerminal emit cursor sequences to stdout if stdout
                      -- is a TTY, so only enable terminal raw/cursor wrapping when live TUI is active.
                      withTermRestoredIfLive action =
                        if live
                          then withTerminalRestored isTty action
                          else action
                      withResizeIfLive onResize action =
                        if live
                          then withWindowResizeHandler onResize action
                          else action

                  -- Guarantee terminal restoration under all exit paths (§20)
                  withTermRestoredIfLive $
                    withResizeIfLive (do
                      d <- getTerminalDimensions
                      modifyMVar_ tuiVar (\s -> pure s { tsDimensions = d })) $ do
                      -- 3. Run live display loop in background
                      -- Live in-place frames only on a real terminal, not in plain view,
                      -- and never when --json - owns stdout.
                      let stopLive mt = mapM_ (\t -> killThread t >> consoleClear console) mt
                      bracket (if live
                                 then Just <$> forkIO (liveRenderLoop console usualTime caps resolvedTheme modelVar tuiVar)
                                 else pure Nothing)
                              stopLive $ \renderThread ->
                        -- 3b. Interactive keyboard input loop if attached to a live terminal (§12.6, §14, §15)
                        bracket (if isTty && live
                                   then Just <$> forkIO (interactiveInputLoop console caps tuiVar modelVar)
                                   else pure Nothing)
                                (\mIn -> case mIn of Just inTid -> killThread inTid; Nothing -> pure ()) $ \_ -> do

                        -- 4. Invoke cabal build passing wrapper and BUILDR_SOCKET
                        curEnv <- getEnvironment
                        -- --errors reaches the wrapper, which formats GHC's diagnostics
                        -- (previously parsed but never used)
                        let styleName = case errStyle of ErrorFriendly -> "friendly"; ErrorClassic -> "classic"
                            buildrEnv = ("BUILDR_SOCKET", sockPath) : ("BUILDR_ERROR_STYLE", styleName)
                                        : filter ((/= "BUILDR_ERROR_STYLE") . fst) curEnv
                            cabalArgsAll = [ "build", "-w", ghcLink ]
                                        <> [ "--keep-going" | keepGoing ]
                                        <> targets
                                        <> cabalArgs
                            cabalProc = (proc "cabal" cabalArgsAll)
                              { env          = Just buildrEnv
                              , std_in       = Inherit
                              , std_out      = CreatePipe
                              -- live: buildr prints cabal/GHC stderr above the frame
                              , std_err      = if live then CreatePipe else Inherit
                              , create_group = True
                              , use_process_jobs = True  -- Win32 Job Object; no-op on POSIX (R-04)
                              }

                        cancelledRef <- newIORef False
                        childDoneRef <- newIORef False
                        let onAbort = writeIORef cancelledRef True

                            awaitBounded wasCancelled act =
                              if wasCancelled
                                then void_ (timeout 2_000_000 act)
                                else act
                            void_ m = m >> pure ()

                            finalizeAndReport :: Maybe (Async ()) -> Async () -> Async () -> ProcessHandle -> IO BuildRunResult
                            finalizeAndReport loader errWorker cabalWorker ph = do
                              eWait <- try (withProcessGroupSignals ph onAbort (waitForProcess ph))
                              (code, wasCancelled) <- case eWait of
                                Right ec -> do
                                  writeIORef childDoneRef True
                                  c <- readIORef cancelledRef
                                  pure (ec, c)
                                Left (_ :: IOException) -> do
                                  -- Signal handler already forwarded the signal once (audit F-06).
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
                              -- VIS-5: stop and erase the live frame before anything permanent
                              stopLive renderThread
                              when live (TIO.hPutStr humanH (formatOsc9Progress caps TaskbarClear 0))
                              -- compact (zen) ends with its one-line status; it has no summary block,
                              -- and the live frame was just erased, so this line is the result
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
            ExitSuccess   -> BuildSuccess
            ExitFailure _ -> BuildFailed
      done = mkEvent 0 (fromIntegral nowNs) SrcBuildr ValueDerived
               (PayloadBuildDone outcome (BuildCounts (c "done") (c "failed") (c "blocked") (c "not_reached") (c "skipped")) wallNs)
  logEvent done
  modifyMVar modelVar $ \cur ->
    let settled = if wasCancelled then markModelCancelled cur else cur
        next    = applyEvent settled done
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
    Just p  -> TIO.hPutStr humanH (asciiFor glyphs (renderComparison (compareBuilds p cur)))
    Nothing -> TIO.hPutStrLn humanH "vs previous build: none recorded for this project yet"
  hFlush humanH
  savePreviousSummary path cur

-- | Places a shim executable for @target@ at @dst@.
-- On POSIX, atomically creates or updates a symlink.
-- On Windows, atomically copies the executable (avoiding Developer Mode /
-- admin privileges required for file symlinks) and skips copying when size
-- and mtime are already up to date.
ensureShim :: FilePath -> FilePath -> IO ()
ensureShim target dst = do
#if defined(mingw32_HOST_OS)
  upToDate <- do
    dstExists <- doesFileExist dst
    if not dstExists
      then pure False
      else do
        eCheck <- trySync $ do
          szSrc <- getFileSize target
          szDst <- getFileSize dst
          mtSrc <- getModificationTime target
          mtDst <- getModificationTime dst
          pure (szSrc == szDst && mtDst >= mtSrc)
        case eCheck of
          Right ok -> pure ok
          Left _   -> pure False
  unless upToDate $ do
    n <- getMonotonicTimeNSec
    let tmp = dst <> ".tmp" <> show n
    copyFile target tmp `onException` ignoreSync (removeFile tmp)
    renamePath tmp dst `onException` ignoreSync (removeFile tmp)
#else
  current <- trySync (getSymbolicLinkTarget dst)
  case current of
    Right t | t == target -> pure ()
    _ -> do
      n <- getMonotonicTimeNSec
      let tmp = dst <> ".tmp" <> show n
      createFileLink target tmp
      renamePath tmp dst
#endif

-- | True when plan.json exists and is newer than every project/package file
-- that can change the plan (.cabal files, cabal.project, cabal.project.local,
-- cabal.project.freeze) across the workspace and every package directory listed
-- in plan.json, guarding against symlink cycles (audit F-10).
planIsFresh :: FilePath -> IO Bool
planIsFresh planPath = do
  exists <- doesFileExist planPath
  if not exists then pure False else do
    ePlanT <- try (getModificationTime planPath) :: IO (Either IOException UTCTime)
    case ePlanT of
      Left _ -> pure False
      Right planT -> do
        pkgDirs <- Map.elems <$> loadLocalPackageDirs planPath
        files <- collectPlanFiles ("." : pkgDirs)
        eTimes <- mapM (\f -> try (getModificationTime f) :: IO (Either IOException UTCTime)) files
        pure (all (\case Right t -> t < planT; Left _ -> False) eTimes)
  where
    ignoredDirs = [".git", "dist-newstyle", ".stack-work", "_build", ".bgo", "tmp"]
    relevant f = takeExtension f == ".cabal"
              || takeFileName f `elem` ["cabal.project", "cabal.project.local", "cabal.project.freeze"]
    collectPlanFiles roots = go Set.empty roots []
    go _ [] acc = pure acc
    go visited (d:ds) acc = do
      eCanon <- try (canonicalizePath d) :: IO (Either IOException FilePath)
      case eCanon of
        Left _ -> go visited ds acc
        Right cd
          | Set.member cd visited -> go visited ds acc
          | otherwise -> do
              eEntries <- try (listDirectory d) :: IO (Either IOException [FilePath])
              case eEntries of
                Left _ -> go (Set.insert cd visited) ds acc
                Right entries -> do
                  (subDirs, relFiles) <- foldM (\(sds, rfs) e -> do
                    let fp = d </> e
                    isDir <- doesDirectoryExist fp
                    if isDir
                      then pure (if e `elem` ignoredDirs then sds else fp : sds, rfs)
                      else pure (sds, if relevant fp then fp : rfs else rfs)
                    ) ([], []) entries
                  go (Set.insert cd visited) (subDirs <> ds) (relFiles <> acc)

-- | Copies cabal/GHC stderr to the terminal above the live frame, line by line.
forwardStderr :: SanitizePolicy -> (Text -> Text) -> LiveConsole -> Handle -> IO ()
forwardStderr sanPol toTerm console h = do
  eof <- hIsEOF h
  unless eof $ do
    line <- TIO.hGetLine h
    consolePrintAbove console (sanitizeLine sanPol (toTerm line))
    forwardStderr sanPol toTerm console h

-- | History pruning for this build (pending E3): drop this project's and
-- toolchain's entries for modules that no longer exist in a unit this build
-- knows about. Units absent from the model are left alone.
pruneFor :: HistoryCtx -> BuildModel -> HistoryCache -> HistoryCache
pruneFor hctx m = pruneHistory same exists
  where
    same k = hkProjectPath k == hcProject hctx && hkGhcVersion k == hcGhcVersion hctx
          && hkCabalVersion k == hcCabalVersion hctx && hkOptLevel k == hcOptLevel hctx
          && hkJobs k == hcJobs hctx
    exists k = case Map.lookup (UnitId (hkUnitId k)) (bmUnits m) of
      Nothing -> True
      Just u  -> Map.member (ModuleName (hkModule k)) (uiModules u)

-- | Holds events until the build plan is known, so no event is ever matched
-- against units that do not exist yet. @Nothing@ = open; @Just q@ = closed
-- with held events (newest first).
newtype PlanGate = PlanGate (MVar (Maybe [Event]))

newPlanGate :: Bool -> IO PlanGate
newPlanGate open = PlanGate <$> newMVar (if open then Nothing else Just [])

planGateClosed :: PlanGate -> IO Bool
planGateClosed (PlanGate v) = isJust <$> readMVar v

-- | Delivers an event now if the gate is open, otherwise holds it.
gatedEvent :: PlanGate -> (Event -> IO ()) -> Event -> IO ()
gatedEvent (PlanGate v) handler ev = modifyMVar_ v $ \case
  Nothing -> handler ev >> pure Nothing
  Just q  -> pure (Just (ev : q))

-- | Runs @applyPlan@, then delivers every held event in arrival order, then
-- opens the gate. Idempotent: a second call does nothing.
openPlanGate :: PlanGate -> (Event -> IO ()) -> IO () -> IO ()
openPlanGate (PlanGate v) handler applyPlan = modifyMVar_ v $ \case
  Nothing -> pure Nothing
  Just q  -> applyPlan >> mapM_ handler (reverse q) >> pure Nothing

-- | Waits for the running @cabal build@ to write a new plan.json (newer than
-- @before@) that parses, then opens the gate with it. If no new plan appears
-- within 1.5 s the existing one is used: cabal does not rewrite an unchanged
-- plan. Cancelled by the caller when cabal exits.
deferredPlanLoader :: Maybe UTCTime -> ([PlanUnit] -> IO ()) -> IO ()
deferredPlanLoader before open = go (0 :: Int)
  where
    go n = do
      t <- planModTime defaultPlanPath
      let newer = case (t, before) of
            (Just a, Just b) -> a > b
            (Just _, Nothing) -> True
            _ -> False
      if newer || (n >= 50 && isJust t)
        then do
          r <- loadPlanJson defaultPlanPath
          case r of
            Right us -> open us
            Left _   -> threadDelay 30000 >> go (n + 1)   -- still being written
        else threadDelay 30000 >> go (n + 1)

planModTime :: FilePath -> IO (Maybe UTCTime)
planModTime p = do
  e <- doesFileExist p
  if e then either (\(_ :: IOException) -> Nothing) Just <$> try (getModificationTime p) else pure Nothing

-- | Surfaces IPC frames that did not become events (audit R-11: no silent loss).
reportIpcStats :: IpcServerHandle -> IO ()
reportIpcStats h = ipcServerStats h >>= reportStats

reportStats :: IpcStats -> IO ()
reportStats st =
  when (isMalformed st > 0 || isOversized st > 0 || isOutOfOrder st > 0) $
    hPutStrLn stderr ("buildr: IPC dropped " <> show (isMalformed st) <> " malformed, "
                      <> show (isOversized st) <> " oversized, and "
                      <> show (isOutOfOrder st) <> " out-of-order frame(s); "
                      <> show (isAccepted st) <> " accepted")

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
    hPutStrLn stderr ("buildr: IPC forcefully cancelled " <> show (isrForcedCancels rep)
                      <> " hung client worker(s) on shutdown")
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
        [ (uiId u, path)   -- unit id, the same key PayloadUnitFailed uses (was package name)
        | u <- Map.elems (bmUnits model)
        , case uiStatus u of
            UnitFailed _ (Just _) -> True
            _                     -> False
        , Just path <- [case uiStatus u of UnitFailed _ mp -> mp; _ -> Nothing]
        ] <> [ (pkg, p) | (pkg, (p, [])) <- Map.toList (bmStoreLogs model) ]
      uniqueCandidates = Map.toList (Map.fromList candidates)
  foldM (\m (pkg, path) -> do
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
    ) model uniqueCandidates

-- | Upfront discovery of module dependency graphs for local Cabal units (§8.2, §10, §14).
discoverLocalUnitGraphs :: [PlanUnit] -> IO [Event]
discoverLocalUnitGraphs units = do
  let localUnits = filter (\u -> puStyle u == StyleLocal) units
  pkgDirs <- loadLocalPackageDirs defaultPlanPath
  fmap concat (mapM (discoverForUnit pkgDirs) localUnits)
  where
    -- Where the component's sources are: the package directory from
    -- plan.json (multi-package projects keep packages in subdirectories),
    -- joined with the component's hs-source-dirs from its .cabal file. If
    -- that cannot be read, fall back to conventional directory names.
    discoverForUnit pkgDirs u = do
      let pkgDir = Map.findWithDefault "." (unUnitId (puId u)) pkgDirs
      cabalFiles <- (filter ((== ".cabal") . takeExtension) <$> listDirectory pkgDir)
                      `catch` \(_ :: IOException) -> pure []
      fromCabal <- case cabalFiles of
        [cf] -> do
          txt <- readUtf8File (pkgDir </> cf) `catch` \(_ :: IOException) -> pure ""
          pure (parseHsSourceDirs (puComponent u) txt)
        _ -> pure Nothing
      let guessed = case puComponent u of
            "lib" -> ["src", "lib", "."]
            comp
              | "exe:" `T.isPrefixOf` comp  -> [T.unpack (T.drop 4 comp), "app", "exe", "src"]
              | "test:" `T.isPrefixOf` comp -> [T.unpack (T.drop 5 comp), "test", "tests"]
              | otherwise                   -> ["src"]
          candidates = map (pkgDir </>) (fromMaybe guessed fromCabal)
      dirsExist <- filterM doesDirectoryExist candidates
      let scanDirs = if isJust fromCabal then dirsExist else take 1 dirsExist
      graphs <- mapM discoverUnitGraph scanDirs
      let mods = concatMap fst graphs
          edges = concatMap snd graphs
      tNs <- getMonotonicTimeNSec
      if null mods
        then pure []
        else pure [mkEvent 2 (fromIntegral tNs) SrcGraph ValueReported (PayloadGraphKnown (puId u) mods edges)]

-- | Concurrently reads Cabal stdout, streaming to console in plain view and updating lifecycle state.
-- When @nonTtyNoteRef@ is @Just ref@, Cabal's bare @"Up to date"@ line is held back
-- (so Vision B3 no-op builds stay a single line) and the non-TTY fallback note is
-- emitted once to @stderr@ on the first substantive output line.
readCabalStdout :: SanitizePolicy -> Handle -> (Event -> IO ()) -> Handle -> ViewMode -> Maybe (IORef Bool) -> IO ()
readCabalStdout sanPol humanH handler hOut viewMode nonTtyNoteRef = do
  eof <- hIsEOF hOut
  unless eof $ do
    line <- TIO.hGetLine hOut
    let safeLine = unSafeText (sanitizeLine sanPol line)
    when (viewMode == ViewPlain) $ case nonTtyNoteRef of
      Nothing -> do
        TIO.hPutStrLn humanH safeLine
        hFlush humanH
      Just ref
        | T.null (T.strip line) || T.strip line == "Up to date" -> pure ()
        | otherwise -> do
            noted <- readIORef ref
            unless noted $ do
              writeIORef ref True
              TIO.hPutStrLn stderr "buildr: stdout is not a TTY; falling back to --view plain"
              hFlush stderr
            TIO.hPutStrLn humanH safeLine
            hFlush humanH
    case parseCabalLifecycleLine line of
      Just payload -> do
        nowNs <- getMonotonicTimeNSec
        let ev = mkEvent 0 (fromIntegral nowNs :: Int64) SrcCabal ValueObserved payload
        handler ev
      Nothing -> pure ()
    readCabalStdout sanPol humanH handler hOut viewMode nonTtyNoteRef

lookupModule :: UnitId -> ModuleName -> BuildModel -> Maybe ModuleStatus
lookupModule uid modName m =
  let inUnit u = miStatus <$> Map.lookup modName (uiModules u)
  in case Map.lookup uid (bmUnits m) >>= inUnit of
       Just st -> Just st
       Nothing -> case [ st | u <- Map.elems (bmUnits m), Just st <- [inUnit u] ] of
                    [st] -> Just st
                    _    -> Nothing

-- | Event sink routing typed-hole suggestions through 'LiveConsole' with
-- glyph-tier ASCII transliteration so live TUI frames are never corrupted
-- (audit F-16).
onIpcEventWithConsole :: SanitizePolicy -> LiveConsole -> GlyphSet -> HistoryCtx -> MVar BuildModel -> MVar HistoryCache -> (Event -> IO ()) -> Bool -> Event -> IO ()
onIpcEventWithConsole sanPol console glyphs hctx modelVar cacheVar record explainHoles ev = do
  m' <- modifyMVar modelVar (\m -> let n = applyEvent m ev in pure (n, n))
  case eventPayload ev of
    PayloadModuleFinished uid modName ->
      case lookupModule uid modName m' of
        Just (ModDone ms alloc) -> do
          let key = HistoryKey (hcProject hctx) (unUnitId uid) (unModuleName modName) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) (hcJobs hctx)
          modifyMVar_ cacheVar (\c -> pure (insertTiming key ms alloc c))
        _ -> pure ()
    PayloadDiagnostic _ diag | explainHoles -> do
      let fits = parseHoleFits (diagMessage diag <> diagHints diag)
      unless (null fits) $ do
        let block = T.unlines $
              ("  [Typed-hole suggestions for " <> T.pack (spanFile (diagSpan diag)) <> ":]")
              : [ "    [" <> T.pack (show (hfIndex f)) <> "] " <> hfExpr f <> " :: " <> hfType f | f <- fits ]
        consolePrintAbove console (sanitize sanPol (asciiFor glyphs block))
    _ -> pure ()
  record ev

-- | Event sink processing incoming wrapper messages over Unix domain socket.
onIpcEvent :: SanitizePolicy -> Handle -> HistoryCtx -> MVar BuildModel -> MVar HistoryCache -> (Event -> IO ()) -> Bool -> Event -> IO ()
onIpcEvent sanPol humanH hctx modelVar cacheVar record explainHoles ev = do
  m' <- modifyMVar modelVar (\m -> let n = applyEvent m ev in pure (n, n))
  case eventPayload ev of
    PayloadModuleFinished uid modName ->
      -- Record the duration/allocation the model actually derived from GHC's
      -- timings, keyed by the real toolchain. Nothing is recorded if the
      -- module is not in a Done state (no fabricated values).
      case lookupModule uid modName m' of
        Just (ModDone ms alloc) -> do
          let key = HistoryKey (hcProject hctx) (unUnitId uid) (unModuleName modName) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) (hcJobs hctx)
          modifyMVar_ cacheVar (\c -> pure (insertTiming key ms alloc c))
        _ -> pure ()
    PayloadDiagnostic _ diag | explainHoles -> do
      let fits = parseHoleFits (diagMessage diag <> diagHints diag)
      unless (null fits) $ do
        let san = unSafeText . sanitizeLine sanPol
        TIO.hPutStrLn humanH ("\n  [Typed-hole suggestions for " <> san (T.pack (spanFile (diagSpan diag))) <> ":]")
        mapM_ (\f -> TIO.hPutStrLn humanH ("    [" <> T.pack (show (hfIndex f)) <> "] " <> san (hfExpr f) <> " :: " <> san (hfType f))) fits
        hFlush humanH
    _ -> pure ()
  record ev

-- | Watch mode rebuilding targets continuously on change (§18, audit F-05).
-- Uses a background content-aware polling watcher started before the initial
-- snapshot. Compiler failures keep watching; cancellation terminates cleanly.
runWatch :: [String] -> IO ()
runWatch targets = do
  putStrLn "=== buildr watch: continuous rebuild mode (default: zen view) ==="
  putStrLn "Note: using content-aware polling (no OS fsnotify backend in this build)."
  putStrLn ("Monitoring workspace files for targets: " <> (if null targets then "all" else unwords targets))
  let opts = BuildOpts ViewZen ErrorClassic True False Nothing Nothing Nothing targets [] False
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
  code <- runWatchLoop defaultWatcherConfig (scanSourceSnapshot ".") oneBuild logMsg
  exitWith code
