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
  ( runBuild
  , reportIpcStats
  , attachFailedStoreLogs
  , discoverLocalUnitGraphs
  , readCabalStdout
  , lookupModule
  , onIpcEvent
  , runWatch
  ) where

import Buildr.Caps
    ( formatOsc9Progress,
      TaskbarState(TaskbarClear),
      TerminalCaps(tcGlyphSet),
      TerminalDimensions(TerminalDimensions) )
import Buildr.Cli.Args
    ( buildrVersionString, parseJobSlots, BuildOpts(BuildOpts) )
import Buildr.Cli.Toolchain
    ( HistoryCtx(hcOptLevel, hcProject, hcGhcVersion, hcCabalVersion),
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
import Buildr.Cli.Watch ( scanSourceModTimes, hasFileChanges )
import Buildr.Compare
    ( compareBuilds,
      defaultSummaryPath,
      loadPreviousSummary,
      renderComparison,
      savePreviousSummary,
      summarizeBuild,
      BuildSummary(bsOutcome) )
import Buildr.Error ( describeError, BuildrError(BuildrIpcError) )
import Buildr.Event
    ( encodeEventLine,
      mkEvent,
      parseCabalLifecycleLine,
      BuildCounts(BuildCounts),
      BuildOutcome(BuildFailed, BuildSuccess),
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
      insertTiming,
      loadHistoryCache,
      pruneHistory,
      saveHistoryCache,
      HistoryCache,
      HistoryKey(HistoryKey, hkProjectPath, hkGhcVersion, hkCabalVersion,
                 hkOptLevel, hkUnitId, hkModule) )
import Buildr.Ipc
    ( createPrivateSessionDir,
      ipcServerStats,
      sessionEndpoint,
      startIpcServer,
      stopIpcServer,
      IpcServerHandle,
      IpcStats(isAccepted, isMalformed, isOversized) )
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
    ( formatCancellationSummary,
      forwardAbortSignals,
      withProcessGroupSignals,
      withTerminalRestored,
      withWindowResizeHandler )
import Buildr.Terminal
    ( detectTerminalCaps, getTerminalDimensions, tolerantInput )
import Buildr.Theme ( getThemeByName, rasikaTheme )
import Buildr.Utf8 ( readUtf8File )
import Buildr.View
    ( ViewMode(ViewZen, ViewPlain),
      isNoOpBuild,
      renderNoOpLine,
      renderSummaryBlockWithCaps,
      renderViewWithDimsAndCaps )
import Control.Concurrent
    ( killThread, threadDelay, forkIO, getNumCapabilities )
import Control.Concurrent.Async ( async, cancel, wait )
import Control.Concurrent.MVar
    ( MVar, modifyMVar, modifyMVar_, newMVar, readMVar )
import Control.Exception
    ( SomeException, IOException, bracket, handle, try, catch )
import Control.Monad ( when, forM_, filterM, foldM, unless )
import Data.Int ( Int64 )
import Data.Maybe ( fromMaybe, isJust )
import Data.Text ( Text )
import Data.Time ( UTCTime )
import GHC.Clock ( getMonotonicTimeNSec )
import System.Directory
    ( canonicalizePath,
      createDirectoryIfMissing,
      createFileLink,
      doesDirectoryExist,
      doesFileExist,
      findExecutable,
      getModificationTime,
      getSymbolicLinkTarget,
      listDirectory,
      removeDirectoryRecursive,
      renamePath )
import System.Environment ( getEnvironment )
import System.Exit ( ExitCode(..), exitFailure, exitWith )
import System.FilePath
    ( takeDirectory, (</>), takeExtension, takeFileName )
import System.IO
    ( Handle,
      stdout,
      stdin,
      hFlush,
      hIsEOF,
      hIsTerminalDevice,
      hPutStrLn,
      stderr )
import System.Process
    ( createProcess,
      proc,
      waitForProcess,
      CreateProcess(use_process_jobs, env, std_in, std_out, std_err,
                    create_group),
      StdStream(Inherit, CreatePipe) )
import qualified Data.ByteString as BS ( appendFile, putStr )
import qualified Data.ByteString.Char8 as BSC8 ()
import qualified Data.Map.Strict as Map
    ( elems, lookup, member, toList, findWithDefault, fromList )
import qualified Data.Text as T
    ( drop, isPrefixOf, lines, pack, unpack )
import qualified Data.Text.IO as TIO ( hGetLine, putStr, putStrLn )

-- | Live compilation orchestration: plans, sets up wrapper IPC, and renders progress.
runBuild :: BuildOpts -> IO ()
runBuild (BuildOpts viewMode errStyle keepGoing explainHoles jsonSink recordFile themeNameOpt targets cabalArgs fullSummary) = do
  startNs <- getMonotonicTimeNSec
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
  do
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
                case recordFile of
                  Just path -> do
                    createDirectoryIfMissing True (takeDirectory path)
                    BS.appendFile path enc
                  Nothing -> pure ()
                case jsonSink of
                  Just "-"  -> BS.putStr enc >> hFlush stdout
                  Just path -> do
                    createDirectoryIfMissing True (takeDirectory path)
                    BS.appendFile path enc
                  Nothing   -> pure ()
                pure n

          modelVar <- newMVar m1

          -- Setup persistent history
          histPath <- defaultHistoryPath
          initialCache <- loadHistoryCache histPath
          cacheVar <- newMVar initialCache

          -- 2. Setup IPC socket and wrapper directory in a private, per-session
          --    runtime directory (audit R-11): no fixed shared /tmp path, so
          --    concurrent sessions cannot collide or hijack each other's socket.
          sessDir <- createPrivateSessionDir >>= \case
            Left ipcErr -> TIO.putStrLn (describeError (BuildrIpcError ipcErr)) >> exitFailure
            Right d     -> pure d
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
              cleanupServer res = do
                case res of
                  Right h -> reportIpcStats h >> stopIpcServer h
                  Left _  -> pure ()
                handle (\(_ :: SomeException) -> pure ()) (removeDirectoryRecursive sessDir)
          createDirectoryIfMissing True wrapBinDir

          -- Locate buildr-ghc with canonical absolute path
          absWrapperPath <- resolveCompanionBinary "buildr-ghc"

          let ghcLink = wrapBinDir </> "ghc"
          ensureSymlink absWrapperPath ghcLink

          -- Also link real ghc-pkg if available
          mGhcPkgPath <- findExecutable "ghc-pkg"
          case mGhcPkgPath of
            Just pkgPath -> do
              absPkgPath <- canonicalizePath pkgPath
              ensureSymlink absPkgPath (wrapBinDir </> "ghc-pkg")
            Nothing -> pure ()

          console <- newLiveConsole
          -- typical (median) time per module from this project's history, same toolchain
          let usualTime uid mn = computeUsualTime
                (HistoryKey (hcProject hctx) (unUnitId uid) (unModuleName mn) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx))
                initialCache
          let handler ev = onIpcEvent hctx modelVar cacheVar logEvent explainHoles ev >> consoleNotify console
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
              TIO.putStrLn (describeError (BuildrIpcError ipcErr))
              exitFailure
            Right serverHandle -> do
              isTty <- hIsTerminalDevice stdin
              initDims <- getTerminalDimensions
              caps <- detectTerminalCaps
              tuiVar <- newMVar (defaultTuiState initDims viewMode)

              -- Guarantee terminal restoration under all exit paths (§20)
              withTerminalRestored (isTty && viewMode /= ViewPlain) $
                withWindowResizeHandler (do
                  d <- getTerminalDimensions
                  modifyMVar_ tuiVar (\s -> pure s { tsDimensions = d })) $ do
                  -- 3. Run live display loop in background
                  -- Live in-place frames only on a real terminal and not in plain
                  -- view; a pipe or log never receives cursor-movement sequences.
                  outTty <- hIsTerminalDevice stdout
                  let live = outTty && viewMode /= ViewPlain
                  let stopLive mt = mapM_ (\t -> killThread t >> consoleClear console) mt
                  bracket (if live
                             then Just <$> forkIO (liveRenderLoop console usualTime caps resolvedTheme modelVar tuiVar)
                             else pure Nothing)
                          stopLive $ \renderThread ->
                    -- 3b. Interactive keyboard input loop if attached to a terminal (§12.6, §14, §15)
                    bracket (if isTty && viewMode /= ViewPlain
                               then Just <$> forkIO (interactiveInputLoop tuiVar modelVar)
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

                    let renderCancellation ph = do
                          nowNs <- getMonotonicTimeNSec
                          let totalWallNs = fromIntegral (nowNs - startNs) :: Int64
                          m <- readMVar modelVar
                          TIO.putStr (formatOsc9Progress caps TaskbarClear 0)
                          TIO.putStr (formatCancellationSummary m totalWallNs)
                          hFlush stdout
                          forwardAbortSignals ph

                    bracket (createProcess cabalProc) (\(_, _, _, ph) -> forwardAbortSignals ph) $ \case
                      (_, Just hOut, mErr, ph) -> do
                        mapM_ tolerantInput (hOut : maybe [] pure mErr)
                        errWorker <- async (mapM_ (forwardStderr (asciiFor (tcGlyphSet caps)) console) mErr)
                        loader <- startPlanLoader
                        cabalWorker <- async (readCabalStdout gated hOut viewMode)
                        let onAbort = renderCancellation ph
                        code <- (withProcessGroupSignals ph onAbort (waitForProcess ph)) `catch` \(_ :: IOException) -> do
                          onAbort
                          exitWith (ExitFailure 130)
                        wait cabalWorker
                        finalizePlan loader
                        endNs <- getMonotonicTimeNSec

                        stopIpcServer serverHandle
                        finalModel <- readMVar modelVar
                        finalCache <- readMVar cacheVar
                        _ <- saveHistoryCache histPath (pruneFor hctx finalModel finalCache)

                        let totalWallNs = fromIntegral (endNs - startNs) :: Int64
                        wait errWorker
                        doneModel <- finishBuild logEvent modelVar code totalWallNs finalModel
                        -- VIS-5: stop and erase the live frame before anything permanent
                        stopLive renderThread
                        TIO.putStr (formatOsc9Progress caps TaskbarClear 0)
                        -- compact (zen) ends with its one-line status; it has no summary block,
                        -- and the live frame was just erased, so this line is the result
                        when (viewMode == ViewZen) $
                          if isNoOpBuild doneModel
                            then reportNoOp caps hctx totalWallNs doneModel
                            else TIO.putStrLn (renderViewWithDimsAndCaps caps resolvedTheme (TerminalDimensions 1 0) ViewZen Nothing doneModel)
                        unless (viewMode == ViewZen) $
                          if isNoOpBuild doneModel && not fullSummary
                            then reportNoOp caps hctx totalWallNs doneModel
                            else do
                              summaryModel <- attachFailedStoreLogs doneModel
                              TIO.putStr (renderSummaryBlockWithCaps caps resolvedTheme summaryModel totalWallNs)
                              reportComparison (tcGlyphSet caps) hctx totalWallNs doneModel
                        exitWith code
                      (_, Nothing, mErr, ph) -> do
                        errWorker <- async (mapM_ (forwardStderr (asciiFor (tcGlyphSet caps)) console) mErr)
                        loader <- startPlanLoader
                        let onAbort = renderCancellation ph
                        code <- (withProcessGroupSignals ph onAbort (waitForProcess ph)) `catch` \(_ :: IOException) -> do
                          onAbort
                          exitWith (ExitFailure 130)
                        finalizePlan loader
                        endNs <- getMonotonicTimeNSec

                        stopIpcServer serverHandle
                        finalModel <- readMVar modelVar
                        finalCache <- readMVar cacheVar
                        _ <- saveHistoryCache histPath (pruneFor hctx finalModel finalCache)

                        let totalWallNs = fromIntegral (endNs - startNs) :: Int64
                        wait errWorker
                        doneModel <- finishBuild logEvent modelVar code totalWallNs finalModel
                        -- VIS-5: stop and erase the live frame before anything permanent
                        stopLive renderThread
                        TIO.putStr (formatOsc9Progress caps TaskbarClear 0)
                        -- compact (zen) ends with its one-line status; it has no summary block,
                        -- and the live frame was just erased, so this line is the result
                        when (viewMode == ViewZen) $
                          if isNoOpBuild doneModel
                            then reportNoOp caps hctx totalWallNs doneModel
                            else TIO.putStrLn (renderViewWithDimsAndCaps caps resolvedTheme (TerminalDimensions 1 0) ViewZen Nothing doneModel)
                        unless (viewMode == ViewZen) $
                          if isNoOpBuild doneModel && not fullSummary
                            then reportNoOp caps hctx totalWallNs doneModel
                            else do
                              summaryModel <- attachFailedStoreLogs doneModel
                              TIO.putStr (renderSummaryBlockWithCaps caps resolvedTheme summaryModel totalWallNs)
                              reportComparison (tcGlyphSet caps) hctx totalWallNs doneModel
                        exitWith code

-- | Closes the build in the model and in the trace: a 'PayloadBuildDone'
-- derived from Cabal's real exit code and the model's own module counts.
-- Before this, live builds never recorded an outcome.
finishBuild :: (Event -> IO ()) -> MVar BuildModel -> ExitCode -> Int64 -> BuildModel -> IO BuildModel
finishBuild logEvent modelVar code wallNs m = do
  nowNs <- getMonotonicTimeNSec
  let counts = countModulesByStatus m
      c k = Map.findWithDefault 0 k counts
      outcome = case code of
        ExitSuccess   -> BuildSuccess
        ExitFailure _ -> BuildFailed
      done = mkEvent 0 (fromIntegral nowNs) SrcBuildr ValueDerived
               (PayloadBuildDone outcome (BuildCounts (c "done") (c "failed") (c "blocked") (c "not_reached") (c "skipped")) wallNs)
  logEvent done
  modifyMVar modelVar (\cur -> let n = applyEvent cur done in pure (n, n))

-- | No-op build (B3): one line instead of the summary; the build is still
-- stored as the comparison baseline.
reportNoOp :: TerminalCaps -> HistoryCtx -> Int64 -> BuildModel -> IO ()
reportNoOp caps hctx wallNs m = do
  path <- defaultSummaryPath
  prev <- loadPreviousSummary path (hcProject hctx)
  let prevFailed = maybe False ((== "failed") . bsOutcome) prev
  TIO.putStr (renderNoOpLine caps prevFailed m wallNs)
  savePreviousSummary path (summarizeBuild (hcProject hctx) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) wallNs m)

-- | Prints the comparison with the previous comparable build of this project,
-- then stores this build as the new baseline. Best-effort: never fails a build.
reportComparison :: GlyphSet -> HistoryCtx -> Int64 -> BuildModel -> IO ()
reportComparison glyphs hctx wallNs m = do
  path <- defaultSummaryPath
  let cur = summarizeBuild (hcProject hctx) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) wallNs m
  prev <- loadPreviousSummary path (hcProject hctx)
  case prev of
    Just p  -> TIO.putStr (asciiFor glyphs (renderComparison (compareBuilds p cur)))
    Nothing -> TIO.putStrLn "vs previous build: none recorded for this project yet"
  savePreviousSummary path cur

-- | Points @link@ at @target@. Untouched if already correct; otherwise a
-- uniquely named link is created and renamed over it, so a concurrent buildr
-- session never sees a missing or half-made shim.
ensureSymlink :: FilePath -> FilePath -> IO ()
ensureSymlink target link = do
  current <- try (getSymbolicLinkTarget link) :: IO (Either SomeException FilePath)
  case current of
    Right t | t == target -> pure ()
    _ -> do
      n <- getMonotonicTimeNSec
      let tmp = link <> ".tmp" <> show n
      createFileLink target tmp
      renamePath tmp link

-- | True when plan.json exists and is newer than every project file that can
-- change the plan (.cabal files, cabal.project, cabal.project.local,
-- cabal.project.freeze) in this directory and its immediate subdirectories.
planIsFresh :: FilePath -> IO Bool
planIsFresh planPath = do
  exists <- doesFileExist planPath
  if not exists then pure False else do
    planT <- getModificationTime planPath
    top <- listDirectory "."
    subs <- fmap concat $ mapM (\d -> do
              isDir <- doesDirectoryExist d
              if isDir && d `notElem` ["dist-newstyle", ".git", ".stack-work"]
                then map (d </>) <$> (listDirectory d `catch` \(_ :: IOException) -> pure [])
                else pure []) top
    let relevant f = takeExtension f == ".cabal" || takeFileName f `elem` ["cabal.project", "cabal.project.local", "cabal.project.freeze"]
    times <- mapM getModificationTime (filter relevant (top <> subs))
    pure (all (< planT) times)

-- | Copies cabal/GHC stderr to the terminal above the live frame, line by line.
forwardStderr :: (Text -> Text) -> LiveConsole -> Handle -> IO ()
forwardStderr toTerm console h = do
  eof <- hIsEOF h
  unless eof $ do
    line <- TIO.hGetLine h
    consolePrintAbove console (toTerm line)
    forwardStderr toTerm console h

-- | History pruning for this build (pending E3): drop this project's and
-- toolchain's entries for modules that no longer exist in a unit this build
-- knows about. Units absent from the model are left alone.
pruneFor :: HistoryCtx -> BuildModel -> HistoryCache -> HistoryCache
pruneFor hctx m = pruneHistory same exists
  where
    same k = hkProjectPath k == hcProject hctx && hkGhcVersion k == hcGhcVersion hctx
          && hkCabalVersion k == hcCabalVersion hctx && hkOptLevel k == hcOptLevel hctx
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
reportIpcStats h = do
  st <- ipcServerStats h
  when (isMalformed st > 0 || isOversized st > 0) $
    hPutStrLn stderr ("buildr: IPC dropped " <> show (isMalformed st) <> " malformed and "
                      <> show (isOversized st) <> " oversized frame(s); "
                      <> show (isAccepted st) <> " accepted")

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
        eTxt <- try (readUtf8File path) :: IO (Either SomeException Text)
        case eTxt of
          Right txt ->
            let allLines = T.lines txt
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
readCabalStdout :: (Event -> IO ()) -> Handle -> ViewMode -> IO ()
readCabalStdout handler hOut viewMode = do
  eof <- hIsEOF hOut
  unless eof $ do
    line <- TIO.hGetLine hOut
    when (viewMode == ViewPlain) $ do
      TIO.putStrLn line
      hFlush stdout
    case parseCabalLifecycleLine line of
      Just payload -> do
        nowNs <- getMonotonicTimeNSec
        let ev = mkEvent 0 (fromIntegral nowNs :: Int64) SrcCabal ValueObserved payload
        handler ev
      Nothing -> pure ()
    readCabalStdout handler hOut viewMode

lookupModule :: UnitId -> ModuleName -> BuildModel -> Maybe ModuleStatus
lookupModule uid modName m =
  let inUnit u = miStatus <$> Map.lookup modName (uiModules u)
  in case Map.lookup uid (bmUnits m) >>= inUnit of
       Just st -> Just st
       Nothing -> case [ st | u <- Map.elems (bmUnits m), Just st <- [inUnit u] ] of
                    [st] -> Just st
                    _    -> Nothing

-- | Event sink processing incoming wrapper messages over Unix domain socket.
onIpcEvent :: HistoryCtx -> MVar BuildModel -> MVar HistoryCache -> (Event -> IO ()) -> Bool -> Event -> IO ()
onIpcEvent hctx modelVar cacheVar record explainHoles ev = do
  m' <- modifyMVar modelVar (\m -> let n = applyEvent m ev in pure (n, n))
  case eventPayload ev of
    PayloadModuleFinished uid modName ->
      -- Record the duration/allocation the model actually derived from GHC's
      -- timings, keyed by the real toolchain. Nothing is recorded if the
      -- module is not in a Done state (no fabricated values).
      case lookupModule uid modName m' of
        Just (ModDone ms alloc) -> do
          let key = HistoryKey (hcProject hctx) (unUnitId uid) (unModuleName modName) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx)
          modifyMVar_ cacheVar (\c -> pure (insertTiming key ms alloc c))
        _ -> pure ()
    PayloadDiagnostic _ diag | explainHoles -> do
      let fits = parseHoleFits (diagMessage diag <> diagHints diag)
      unless (null fits) $ do
        TIO.putStrLn ("\n  [Typed-hole suggestions for " <> T.pack (spanFile (diagSpan diag)) <> ":]")
        mapM_ (\f -> TIO.putStrLn ("    [" <> T.pack (show (hfIndex f)) <> "] " <> hfExpr f <> " :: " <> hfType f)) fits
        hFlush stdout
    _ -> pure ()
  record ev

-- | Watch mode rebuilding targets continuously on change (§18).
runWatch :: [String] -> IO ()
runWatch targets = do
  putStrLn "=== buildr watch: continuous rebuild mode (default: zen view) ==="
  putStrLn ("Monitoring workspace files for targets: " <> (if null targets then "all" else unwords targets))
  -- Perform initial build
  runBuild (BuildOpts ViewZen ErrorClassic True False Nothing Nothing Nothing targets [] False)
  initialTimes <- scanSourceModTimes "."
  watchLoop initialTimes
  where
    watchLoop lastTimes = do
      threadDelay 500000 -- 500ms debounced polling interval (§20)
      currentTimes <- scanSourceModTimes "."
      if hasFileChanges lastTimes currentTimes
        then do
          putStr "\ESC[2J\ESC[H" -- Clear terminal and reposition cursor (§19, §20)
          putStrLn "=== Change detected. Rebuilding... ==="
          runBuild (BuildOpts ViewZen ErrorClassic True False Nothing Nothing Nothing targets [] False)
          watchLoop currentTimes
        else watchLoop lastTimes
