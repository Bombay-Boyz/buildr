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

import Buildr.Cli.Args ( BuildOpts(BuildOpts), parseJobSlots )
import Buildr.Cli.Toolchain
    ( HistoryCtx(hcOptLevel, hcProject, hcGhcVersion, hcCabalVersion),
      resolveCompanionBinary,
      detectHistoryCtx )
import Buildr.Cli.Tui
    ( consoleClear,
      consolePrintAbove,
      defaultTuiState,
      interactiveInputLoop,
      liveRenderLoop,
      newLiveConsole,
      LiveConsole,
      TuiState(tsDimensions) )
import Buildr.Cli.Watch ( scanSourceModTimes, hasFileChanges )
import Buildr.Compare
    ( compareBuilds,
      defaultSummaryPath,
      loadPreviousSummary,
      renderComparison,
      savePreviousSummary,
      summarizeBuild )
import Buildr.Error
    ( describeError, BuildrError(BuildrIpcError, BuildrPlanError) )
import Buildr.Event
    ( encodeEventLine,
      mkEvent,
      parseCabalLifecycleLine,
      BuildCounts(BuildCounts),
      BuildOutcome(BuildFailed, BuildSuccess),
      DiagnosticPayload(diagSpan, diagMessage, diagHints),
      ErrorStyle(ErrorClassic),
      Event(eventPayload),
      EventPayload(PayloadDiagnostic, PayloadSlotsChanged,
                   PayloadPlanReady, PayloadBuildDone, PayloadGraphKnown,
                   PayloadModuleFinished),
      EventSource(SrcCabal, SrcPlan, SrcBuildr, SrcGraph),
      ModuleName(unModuleName),
      PlanUnit(puStyle, puComponent, puId),
      SourceSpan(spanFile),
      UnitId(unUnitId),
      UnitStyle(StyleLocal),
      ValueKind(ValueObserved, ValueDerived, ValueReported) )
import Buildr.Grammar ( ViewMode(..) )
import Buildr.Graph ( discoverUnitGraph )
import Buildr.Hinsight
    ( parseHoleFits, HoleFit(hfType, hfIndex, hfExpr) )
import Buildr.History
    ( defaultHistoryPath,
      insertTiming,
      loadHistoryCache,
      saveHistoryCache,
      HistoryCache,
      HistoryKey(HistoryKey) )
import Buildr.Ipc
    ( createPrivateSessionDir,
      ipcServerStats,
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
import Buildr.Plan ( defaultPlanPath, loadPlanJson )
import Buildr.Signal
    ( formatCancellationSummary,
      forwardAbortSignals,
      withProcessGroupSignals,
      withTerminalRestored,
      withWindowResizeHandler )
import Buildr.Terminal
    ( detectTerminalCaps,
      formatOsc9Progress,
      getTerminalDimensions,
      TaskbarState(TaskbarClear) )
import Buildr.Theme ( getThemeByName, rasikaTheme )
import Buildr.View ( renderSummaryBlockWithCaps )
import Control.Concurrent
    ( killThread,
      MVar,
      threadDelay,
      forkIO,
      getNumCapabilities,
      modifyMVar,
      modifyMVar_,
      newMVar,
      readMVar )
import Control.Concurrent.Async ( async, wait )
import Control.Exception
    ( SomeException, IOException, bracket, handle, try, catch )
import Control.Monad ( when, filterM, foldM, unless )
import Data.Int ( Int64 )
import Data.Maybe ( fromMaybe )
import Data.Text ( Text )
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
      readProcessWithExitCode,
      waitForProcess,
      CreateProcess(use_process_jobs, env, std_in, std_out, std_err,
                    create_group),
      StdStream(Inherit, CreatePipe) )
import qualified Data.ByteString as BS ( appendFile, putStr )
import qualified Data.ByteString.Char8 as BSC8 ( unpack )
import qualified Data.Map.Strict as Map
    ( elems, lookup, toList, findWithDefault, fromList )
import qualified Data.Text as T
    ( drop, isPrefixOf, lines, pack, unpack )
import qualified Data.Text.IO as TIO
    ( hGetLine, putStr, putStrLn, readFile )

-- | Live compilation orchestration: plans, sets up wrapper IPC, and renders progress.
runBuild :: BuildOpts -> IO ()
runBuild (BuildOpts viewMode errStyle keepGoing explainHoles jsonSink recordFile themeNameOpt targets cabalArgs) = do
  startNs <- getMonotonicTimeNSec
  let resolvedTheme = case themeNameOpt of
        Just tName -> fromMaybe rasikaTheme (getThemeByName (T.pack tName))
        Nothing    -> rasikaTheme

  -- 1. Discover build plan with cabal build --dry-run, unless plan.json is
  --    provably current (no extra cabal flags, and newer than every .cabal /
  --    cabal.project* file here). Saves ~0.3-0.9 s per run.
  fresh <- if null cabalArgs then planIsFresh defaultPlanPath else pure False
  (dryCode, dryErr) <-
    if fresh
      then pure (ExitSuccess, "")
      else do
        putStrLn "Discovering Cabal build plan..."
        let dryRunArgs = ["build", "--dry-run"] <> targets <> cabalArgs
        (c, _, e) <- readProcessWithExitCode "cabal" dryRunArgs ""
        pure (c, e)
  if dryCode /= ExitSuccess
    then do
      TIO.putStrLn ("Failed to discover plan: " <> T.pack dryErr)
      exitFailure
    else do
      planResult <- loadPlanJson defaultPlanPath
      case planResult of
        Left err -> do
          TIO.putStrLn (describeError (BuildrPlanError err))
          exitFailure
        Right units -> do
          capsCount <- getNumCapabilities
          planNs <- getMonotonicTimeNSec
          -- Real timestamps on the same monotonic clock as every later event,
          -- so a recorded trace replays with true timing (was t=0).
          let planT = fromIntegral planNs :: Int64
              detectedSlots = fromMaybe (max 1 capsCount) (parseJobSlots (cabalArgs <> targets))
              slotsEvent = mkEvent 1 planT SrcBuildr ValueDerived (PayloadSlotsChanged 0 detectedSlots)
              planEvent = mkEvent 1 planT SrcPlan ValueReported (PayloadPlanReady units)
              m0 = foldEvents initialModel [planEvent, slotsEvent]

          -- Discover upfront module dependency graph for local units (§8.2, §10, §14)
          graphEvents <- discoverLocalUnitGraphs units
          let m1 = foldEvents m0 graphEvents

          let logEvent ev = do
                let enc = encodeEventLine ev   -- already newline-terminated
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

          logEvent planEvent
          mapM_ logEvent graphEvents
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
          -- The socket is per session; the ghc shim is per user and stable.
          -- Cabal records the -w path in its configuration, so a fresh path on
          -- every run made it reconfigure every local package every time.
          let sockPath = sessDir </> "ipc.sock"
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

          bracket (startIpcServer sockPath (onIpcEvent hctx modelVar cacheVar recordFile jsonSink explainHoles)) cleanupServer $ \case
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
                  console <- newLiveConsole
                  let stopLive mt = mapM_ (\t -> killThread t >> consoleClear console) mt
                  bracket (if live
                             then Just <$> forkIO (liveRenderLoop console caps resolvedTheme modelVar tuiVar)
                             else pure Nothing)
                          stopLive $ \renderThread ->
                    -- 3b. Interactive keyboard input loop if attached to a terminal (§12.6, §14, §15)
                    bracket (if isTty && viewMode /= ViewPlain
                               then Just <$> forkIO (interactiveInputLoop tuiVar modelVar)
                               else pure Nothing)
                            (\mIn -> case mIn of Just inTid -> killThread inTid; Nothing -> pure ()) $ \_ -> do

                    -- 4. Invoke cabal build passing wrapper and BUILDR_SOCKET
                    curEnv <- getEnvironment
                    let buildrEnv = ("BUILDR_SOCKET", sockPath) : curEnv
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
                        errWorker <- async (mapM_ (forwardStderr console) mErr)
                        cabalWorker <- async (readCabalStdout hctx hOut modelVar cacheVar recordFile jsonSink explainHoles viewMode errStyle)
                        let onAbort = renderCancellation ph
                        code <- (withProcessGroupSignals ph onAbort (waitForProcess ph)) `catch` \(_ :: IOException) -> do
                          onAbort
                          exitWith (ExitFailure 130)
                        wait cabalWorker
                        endNs <- getMonotonicTimeNSec

                        stopIpcServer serverHandle
                        finalModel <- readMVar modelVar
                        finalCache <- readMVar cacheVar
                        _ <- saveHistoryCache histPath finalCache

                        let totalWallNs = fromIntegral (endNs - startNs) :: Int64
                        wait errWorker
                        doneModel <- finishBuild logEvent modelVar code totalWallNs finalModel
                        -- VIS-5: stop and erase the live frame before anything permanent
                        stopLive renderThread
                        TIO.putStr (formatOsc9Progress caps TaskbarClear 0)
                        unless (viewMode == ViewZen) $ do
                          summaryModel <- attachFailedStoreLogs doneModel
                          TIO.putStr (renderSummaryBlockWithCaps caps resolvedTheme summaryModel totalWallNs)
                          reportComparison hctx totalWallNs doneModel
                        exitWith code
                      (_, Nothing, mErr, ph) -> do
                        errWorker <- async (mapM_ (forwardStderr console) mErr)
                        let onAbort = renderCancellation ph
                        code <- (withProcessGroupSignals ph onAbort (waitForProcess ph)) `catch` \(_ :: IOException) -> do
                          onAbort
                          exitWith (ExitFailure 130)
                        endNs <- getMonotonicTimeNSec

                        stopIpcServer serverHandle
                        finalModel <- readMVar modelVar
                        finalCache <- readMVar cacheVar
                        _ <- saveHistoryCache histPath finalCache

                        let totalWallNs = fromIntegral (endNs - startNs) :: Int64
                        wait errWorker
                        doneModel <- finishBuild logEvent modelVar code totalWallNs finalModel
                        -- VIS-5: stop and erase the live frame before anything permanent
                        stopLive renderThread
                        TIO.putStr (formatOsc9Progress caps TaskbarClear 0)
                        unless (viewMode == ViewZen) $ do
                          summaryModel <- attachFailedStoreLogs doneModel
                          TIO.putStr (renderSummaryBlockWithCaps caps resolvedTheme summaryModel totalWallNs)
                          reportComparison hctx totalWallNs doneModel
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

-- | Prints the comparison with the previous comparable build of this project,
-- then stores this build as the new baseline. Best-effort: never fails a build.
reportComparison :: HistoryCtx -> Int64 -> BuildModel -> IO ()
reportComparison hctx wallNs m = do
  path <- defaultSummaryPath
  let cur = summarizeBuild (hcProject hctx) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) wallNs m
  prev <- loadPreviousSummary path (hcProject hctx)
  case prev of
    Just p  -> TIO.putStr (renderComparison (compareBuilds p cur))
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
forwardStderr :: LiveConsole -> Handle -> IO ()
forwardStderr console h = do
  eof <- hIsEOF h
  unless eof $ do
    line <- TIO.hGetLine h
    consolePrintAbove console line
    forwardStderr console h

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
        eTxt <- try (TIO.readFile path) :: IO (Either SomeException Text)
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
  fmap concat (mapM discoverForUnit localUnits)
  where
    discoverForUnit u = do
      let candidateDirs = case puComponent u of
            "lib"              -> ["src", "lib"]
            "exe:buildr"       -> ["app"]
            "exe:cabal-buildr" -> ["app"]
            "exe:buildr-ghc"   -> ["wrapper"]
            "test:buildr-test" -> ["test"]
            comp
              | "exe:" `T.isPrefixOf` comp  -> [T.unpack (T.drop 4 comp), "app"]
              | "test:" `T.isPrefixOf` comp -> [T.unpack (T.drop 5 comp), "test"]
              | otherwise                   -> ["src"]
      dirsExist <- filterM doesDirectoryExist candidateDirs
      case dirsExist of
        (d:_) -> do
          (mods, edges) <- discoverUnitGraph d
          tNs <- getMonotonicTimeNSec
          if null mods
            then pure []
            else pure [mkEvent 2 (fromIntegral tNs) SrcGraph ValueReported (PayloadGraphKnown (puId u) mods edges)]
        [] -> pure []

-- | Concurrently reads Cabal stdout, streaming to console in plain view and updating lifecycle state.
readCabalStdout :: HistoryCtx -> Handle -> MVar BuildModel -> MVar HistoryCache -> Maybe FilePath -> Maybe FilePath -> Bool -> ViewMode -> ErrorStyle -> IO ()
readCabalStdout hctx hOut modelVar cacheVar maybeLogPath maybeJsonPath explainHoles viewMode errStyle = do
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
        onIpcEvent hctx modelVar cacheVar maybeLogPath maybeJsonPath explainHoles ev
      Nothing -> pure ()
    readCabalStdout hctx hOut modelVar cacheVar maybeLogPath maybeJsonPath explainHoles viewMode errStyle

lookupModule :: UnitId -> ModuleName -> BuildModel -> Maybe ModuleStatus
lookupModule uid modName m =
  let inUnit u = miStatus <$> Map.lookup modName (uiModules u)
  in case Map.lookup uid (bmUnits m) >>= inUnit of
       Just st -> Just st
       Nothing -> case [ st | u <- Map.elems (bmUnits m), Just st <- [inUnit u] ] of
                    [st] -> Just st
                    _    -> Nothing

-- | Event sink processing incoming wrapper messages over Unix domain socket.
onIpcEvent :: HistoryCtx -> MVar BuildModel -> MVar HistoryCache -> Maybe FilePath -> Maybe FilePath -> Bool -> Event -> IO ()
onIpcEvent hctx modelVar cacheVar maybeLogPath maybeJsonPath explainHoles ev = do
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
  let encoded = encodeEventLine ev
  case maybeLogPath of
    Just path -> do
      createDirectoryIfMissing True (takeDirectory path)
      BS.appendFile path encoded
    Nothing   -> pure ()
  case maybeJsonPath of
    Just "-"  -> TIO.putStr (T.pack (BSC8.unpack encoded))
    Just path -> do
      createDirectoryIfMissing True (takeDirectory path)
      BS.appendFile path encoded
    Nothing   -> pure ()

-- | Watch mode rebuilding targets continuously on change (§18).
runWatch :: [String] -> IO ()
runWatch targets = do
  putStrLn "=== buildr watch: continuous rebuild mode (default: zen view) ==="
  putStrLn ("Monitoring workspace files for targets: " <> (if null targets then "all" else unwords targets))
  -- Perform initial build
  runBuild (BuildOpts ViewZen ErrorClassic True False Nothing Nothing Nothing targets [])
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
          runBuild (BuildOpts ViewZen ErrorClassic True False Nothing Nothing Nothing targets [])
          watchLoop currentTimes
        else watchLoop lastTimes
