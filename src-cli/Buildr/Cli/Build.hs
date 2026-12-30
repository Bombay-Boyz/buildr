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
-- "Buildr.Cli.Build.Stream", and "Buildr.Cli.Build.Finalize".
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
  , planIsFresh
  , resolvePlanPath
  , loadThemeSpec
  , lookupModule
  , onIpcEvent
  , onIpcEventWithConsole
  , runWatch
  ) where

import Brick.BChan (BChan, newBChan, writeBChan)
import Buildr.Analytics
  ( AnalyticsOptions (..)
  , buildReport
  , defaultAnalyticsOptions
  )
import Buildr.Caps
  ( TerminalCaps (tcColorDepth, tcGlyphSet)
  , TerminalDimensions (tdCols, tdRows)
  )
import Buildr.Cli.Args (BuildOpts (BuildOpts), buildrVersionString, extractCompilerOverride, parseJobSlots, validateTraceTargets)
import Buildr.Cli.Build.Finalize
  ( BuildRunResult (..)
  , attachFailedStoreLogs
  , finishBuild
  , pruneFor
  , reportIpcStats
  , reportIpcStopReport
  , reportIpcStopReportWith
  , reportNoOp
  , runBuildResultToExitCode
  )
import Buildr.Cli.Build.Plan
  ( deferredPlanLoaderFrom
  , discoverLocalUnitGraphsFrom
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
  , readCabalStdoutWithMeta
  , withOptionalTraceSink
  )
import Buildr.Cli.Toolchain
  ( CompilerSupport (..)
  , GhcCapabilities (..)
  , HistoryCtx (hcCabalVersion, hcGhcVersion, hcJobs, hcOptLevel, hcProject)
  , detectHistoryCtxFor
  , probeGhcCapabilitiesFor
  , resolveCompanionBinary
  )
import Buildr.Cli.Tui (consoleNotify, newLiveConsole)
import Buildr.Cli.Watch
  ( WatchBackend (wbKind)
  , WatchBackendKind (..)
  , WatchBuildResult (..)
  , defaultWatcherConfig
  , runWatchLoopWith
  , scanSourceSnapshot
  , selectWatchBackend
  )
import Buildr.Compare (BuildSummary (bsWallMs), compareBuilds, defaultBuildHistoryPath, defaultSummaryPath, loadBuildHistory, loadPreviousSummary, recordBuildHistory, savePreviousSummary, summarizeBuild)
import Buildr.Compare qualified as Cmp (renderComparison)
import Buildr.Config
  ( ResolvedBuildConfig (resErrorStyle, resExplainHoles, resKeepGoing, resThemeName, resViewMode)
  , emptyBuildConfig
  , resolveEffectiveConfig
  )
import Buildr.Error (BuildrError (BuildrConfigError, BuildrIpcError), ConfigError (ConfigDuplicateTraceSink, ConfigInvalidOption), describeConfigError, describeError)
import Buildr.Event
  ( ErrorStyle (ErrorClassic, ErrorFriendly)
  , Event (eventSeq, eventTimestamp)
  , EventPayload (PayloadBuildStarted, PayloadPlanReady, PayloadSlotsChanged)
  , EventSource (SrcBuildr, SrcPlan)
  , ModuleName (ModuleName)
  , PlanUnit (puId)
  , UnitId (UnitId)
  , ValueKind (ValueDerived, ValueObserved, ValueReported)
  , encodeEventLine
  , mkEvent
  )
import Buildr.Exception (ignoreSync, tryIO)
import Buildr.Export (renderChromeTrace, renderSarif, renderStepSummary)
import Buildr.Grammar
  ( ViewMode (ViewDashboard, ViewLinear, ViewPlain)
  , asciiFor
  )
import Buildr.History
  ( HistoryCache (hcEntries)
  , HistoryKey (hkCabalVersion, hkGhcVersion, hkJobs, hkModule, hkOptLevel, hkProjectPath, hkUnitId)
  , ModuleTimingHistory (mthDurationsMs)
  , defaultHistoryPath
  , emptyHistoryCache
  , loadHistoryCache
  , mergeHistoryCaches
  , updateHistoryCache
  )
import Buildr.Ipc (createPrivateSessionDir, sessionEndpoint, startIpcServer, stopIpcServerReport)
import Buildr.Model (BuildModel (bmDiagnosticRecords), applyEvent, foldEvents, initialModel)
import Buildr.Plan (loadLocalPackageDirs, loadPlanJson)
import Buildr.Signal
  ( forwardAbortSignals
  , withProcessGroupSignals
  )
import Buildr.Term (TermEvent (TeBuildFinished, TeReport), captureDiagnosticExcerptsWithDirs, runUnifiedBrickUi)
import Buildr.Terminal (detectTerminalCaps, getTerminalDimensions, tolerantInput)
import Buildr.Terminal.Sanitize (SanitizePolicy (SgrOnly, StripAll), sanitizeLine, unSafeText)
import Buildr.Text (isNoOpBuild, renderBuildReportTextWithTheme)
import Buildr.Theme (ColorDepth (DepthMonochrome), Theme, getThemeByName, parseThemeToml)
import Buildr.Utf8 (readUtf8File)
import Control.Applicative ((<|>))
import Control.Concurrent (getNumCapabilities, threadDelay)
import Control.Concurrent.Async (Async, cancel, wait, withAsync)
import Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import Control.Exception (bracket)
import Control.Monad (forM_, unless, void, when)
import Data.ByteString qualified as BS (hPut)
import Data.ByteString.Lazy qualified as BSL (writeFile)
import Data.Char (toLower)
import Data.Either (fromRight)
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map (fromList, mapKeys, toList)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T (isPrefixOf, pack, strip, unpack)
import Data.Text.IO qualified as TIO (appendFile, hGetLine, hPutStr, hPutStrLn)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, exeExtension, findExecutable, removeDirectoryRecursive)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO (hClose, hFlush, hIsEOF, hIsTerminalDevice, stderr, stdin, stdout)
import System.Process
  ( CreateProcess (create_group, env, std_err, std_in, std_out, use_process_jobs)
  , ProcessHandle
  , StdStream (CreatePipe, Inherit)
  , createProcess
  , proc
  , waitForProcess
  )
import System.Timeout (timeout)

-- | Resolves a target path via its canonical parent directory so symlinks
-- pointing to the same trace file are detected before running (R-M04).
canonicalizeTarget :: FilePath -> IO FilePath
canonicalizeTarget p
  | p == "-" = pure p
  | otherwise = do
      eParent <- tryIO (canonicalizePath (takeDirectory p))
      pure $ case eParent of
        Right dir -> dir </> takeFileName p
        Left _ -> p

-- | Live compilation orchestration: plans, sets up wrapper IPC, and renders progress.
runBuild :: BuildOpts -> IO BuildRunResult
runBuild opts@(BuildOpts _ _ _ _ jsonSink recordFile _ _ _ _ _ _ _) =
  case validateTraceTargets recordFile jsonSink of
    Left cfgErr -> do
      TIO.hPutStrLn stderr (describeConfigError cfgErr)
      hFlush stderr
      pure (BuildInfrastructureFailure (BuildrConfigError cfgErr))
    Right () -> case (recordFile, jsonSink) of
      (Just r, Just j) | j /= "-" -> do
        cr <- canonicalizeTarget r
        cj <- canonicalizeTarget j
        if cr == cj
          then do
            let cfgErr = ConfigDuplicateTraceSink r j
            TIO.hPutStrLn stderr (describeConfigError cfgErr)
            hFlush stderr
            pure (BuildInfrastructureFailure (BuildrConfigError cfgErr))
          else runBuildValidated opts
      _ -> runBuildValidated opts

-- | Resolves @plan.json@ path honoring Cabal @--builddir@ and @--project-dir@ flags (R-M02).
resolvePlanPath :: [String] -> FilePath
resolvePlanPath args =
  let (mBuildDir, mProjDir) = scanDirs Nothing Nothing args
      baseDir = fromMaybe "dist-newstyle" mBuildDir
      root = fromMaybe "." mProjDir
   in if null root || root == "." then baseDir </> "cache" </> "plan.json" else root </> baseDir </> "cache" </> "plan.json"
 where
  scanDirs bd pd [] = (bd, pd)
  scanDirs _ pd ("--builddir" : v : rest) = scanDirs (Just v) pd rest
  scanDirs bd _ ("--project-dir" : v : rest) = scanDirs bd (Just v) rest
  scanDirs bd pd (tok : rest)
    | "--builddir=" `T.isPrefixOf` T.pack tok = scanDirs (Just (drop 11 tok)) pd rest
    | "--project-dir=" `T.isPrefixOf` T.pack tok = scanDirs bd (Just (drop 14 tok)) rest
    | otherwise = scanDirs bd pd rest

runBuildValidated :: BuildOpts -> IO BuildRunResult
runBuildValidated (BuildOpts reqViewMode errStyle keepGoing explainHoles jsonSink recordFile sarifFile chromeTraceFile themeNameOpt targets cabalArgs fullSummary noWait) = do
  eTheme <- loadThemeSpec (fromMaybe "rasika" themeNameOpt)
  case eTheme of
    Left themeErr -> do
      let cfgErr = ConfigInvalidOption themeErr
      TIO.hPutStrLn stderr (describeConfigError cfgErr)
      hFlush stderr
      pure (BuildInfrastructureFailure (BuildrConfigError cfgErr))
    Right activeTheme -> runBuildWithTheme activeTheme reqViewMode errStyle keepGoing explainHoles jsonSink recordFile sarifFile chromeTraceFile targets cabalArgs fullSummary noWait

loadThemeSpec :: String -> IO (Either Text Theme)
loadThemeSpec spec =
  case getThemeByName (T.pack spec) of
    Just t -> pure (Right t)
    Nothing -> do
      exists <- doesFileExist spec
      if not exists
        then pure (Left ("Unknown theme or file not found: '" <> T.pack spec <> "'. Use rasika, rasika-light, plain, or a .toml theme file."))
        else do
          eContent <- tryIO (readUtf8File spec)
          pure $ case eContent of
            Left ex -> Left ("Failed to read theme file '" <> T.pack spec <> "': " <> T.pack (show ex))
            Right txt -> parseThemeToml txt

runBuildWithTheme :: Theme -> ViewMode -> ErrorStyle -> Bool -> Bool -> Maybe String -> Maybe String -> Maybe String -> Maybe String -> [String] -> [String] -> Bool -> Bool -> IO BuildRunResult
runBuildWithTheme activeTheme reqViewMode errStyle keepGoing explainHoles jsonSink recordFile sarifFile chromeTraceFile targets cabalArgs fullSummary noWait = do
  startNs <- getMonotonicTimeNSec
  outTty <- hIsTerminalDevice stdout
  inTty <- hIsTerminalDevice stdin
  let nonTtyFallback = not outTty && jsonSink /= Just "-" && reqViewMode /= ViewPlain && reqViewMode /= ViewLinear
      viewMode = if nonTtyFallback then ViewPlain else reqViewMode
      useBrick = outTty && inTty && jsonSink /= Just "-" && not noWait
      planPath = resolvePlanPath cabalArgs
  nonTtyNoteRef <- if nonTtyFallback then Just <$> newIORef False else pure Nothing
  let outPlan = makeOutputPlan jsonSink viewMode outTty
      humanH = opHumanHandle outPlan

  -- 1. The build plan. If plan.json is provably current (no extra cabal
  --    flags, newer than every .cabal / cabal.project* file) it is read now.
  --    Otherwise there is no separate `cabal build --dry-run` any more: cabal
  --    build itself writes plan.json before compiling, and events are held
  --    until it appears (see 'PlanGate').
  fresh <- if null cabalArgs then planIsFresh planPath else pure False
  planBefore <- planModTime planPath
  upfront <- if fresh then either (const Nothing) Just <$> loadPlanJson planPath else pure Nothing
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

      -- Discover upfront module dependency graph for local units
      graphEvents <- if isJust upfront then discoverLocalUnitGraphsFrom planPath units else pure []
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

      -- 2. Private per-session IPC runtime directory.
      eSessDir <- createPrivateSessionDir
      case eSessDir of
        Left ipcErr -> do
          TIO.hPutStrLn humanH (describeError (BuildrIpcError ipcErr))
          hFlush humanH
          pure (BuildInfrastructureFailure (BuildrIpcError ipcErr))
        Right sessDir -> do
          let (mUserGhc, cabalArgsNoW) = extractCompilerOverride cabalArgs
          hctx <- detectHistoryCtxFor mUserGhc cabalArgs
          buildHistPath <- defaultBuildHistoryPath
          buildHist <- loadBuildHistory buildHistPath (hcProject hctx)
          let buildHistMs = map bsWallMs buildHist
          startedNs <- getMonotonicTimeNSec
          let startEv =
                mkEvent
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
          logEvent startEv
          modifyMVar_ modelVar (pure . (`applyEvent` startEv))
          when (isJust upfront) (logEvent planEvent)
          logEvent slotsEvent
          mapM_ logEvent graphEvents
          let sockPath = sessionEndpoint sessDir
              -- Keep shim dir in the lstat-verified 0700 per-user parent directory
              -- (R-H01) with a stable path across invocations so Cabal no-op builds
              -- do not reconfigure on every run.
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
          let userHasGhcPkg =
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
          absWrapperCanon <- canonicalizePath absWrapperPath
          realGhcEnv <- case mRealGhcPath of
            Just p -> do
              absReal <- canonicalizePath p
              if absReal == absWrapperCanon
                then do
                  TIO.hPutStrLn stderr ("buildr: BUILDR_REAL_GHC resolves to wrapper itself (" <> T.pack absReal <> "); refusing recursive invocation")
                  pure []
                else pure [("BUILDR_REAL_GHC", absReal)]
            Nothing -> pure []

          ghcPkgArgs <-
            if userHasGhcPkg
              then pure []
              else do
                let hcVer = T.unpack (hcGhcVersion hctx)
                    verNames =
                      ["ghc-pkg-" <> hcVer | hcVer /= "unknown" && not (null hcVer)]
                        <> ["ghc-pkg"]
                    findFirstExe [] = pure Nothing
                    findFirstExe (c : cs) = do
                      ok <- doesFileExist c
                      if ok then pure (Just c) else findFirstExe cs
                mSiblingPkg <- case mRealGhcPath of
                  Just p -> do
                    absReal <- canonicalizePath p
                    findFirstExe [takeDirectory absReal </> (n <> exeExtension) | n <- verNames]
                  Nothing -> pure Nothing
                mGhcPkgPath <- case mSiblingPkg of
                  Just s -> pure (Just s)
                  Nothing -> do
                    let findOnPath [] = pure Nothing
                        findOnPath (n : ns) = do
                          m <- findExecutable n
                          case m of
                            Just x -> pure (Just x)
                            Nothing -> findOnPath ns
                    findOnPath verNames
                case mGhcPkgPath of
                  Just pkgPath -> do
                    absPkgPath <- canonicalizePath pkgPath
                    pure ["--with-hc-pkg=" <> absPkgPath]
                  Nothing -> pure []

          caps <- detectTerminalCaps
          let sanPol = if not outTty || tcColorDepth caps == DepthMonochrome then StripAll else SgrOnly
          console <- newLiveConsole humanH
          unitMetaRef <- newIORef (Map.fromList [(puId pu, pu) | pu <- units])
          initPkgDirs <- loadLocalPackageDirs planPath
          pkgDirsRef <- newIORef (Map.mapKeys UnitId initPkgDirs)
          let modHistMap =
                Map.fromList
                  [ ((UnitId (hkUnitId k), ModuleName (hkModule k)), mthDurationsMs v)
                  | (k, v) <- Map.toList (hcEntries initialCache)
                  , hkProjectPath k == hcProject hctx
                  , hkGhcVersion k == hcGhcVersion hctx
                  , hkCabalVersion k == hcCabalVersion hctx
                  , hkOptLevel k == hcOptLevel hctx
                  , hkJobs k == hcJobs hctx
                  ]
              mkAnalyticsOpts mWallNs mCmpLine mExcerpts = do
                nowNs <- getMonotonicTimeNSec
                um <- readIORef unitMetaRef
                let elapsed = max 0 (fromIntegral (nowNs - startNs) :: Int64)
                pure
                  defaultAnalyticsOptions
                    { aoWallNs = mWallNs
                    , aoElapsedNs = Just elapsed
                    , aoUnitMeta = um
                    , aoModuleHistory = modHistMap
                    , aoBuildHistoryMs = buildHistMs
                    , aoComparisonLine = mCmpLine
                    , aoSourceExcerpts = mExcerpts
                    }
              snapshotReport mChan mWallNs mCmpLine mModel = do
                pDirs <- readIORef pkgDirsRef
                excerpts <- captureDiagnosticExcerptsWithDirs pDirs (bmDiagnosticRecords mModel)
                opts <- mkAnalyticsOpts mWallNs mCmpLine excerpts
                let rep = buildReport opts mModel
                forM_ mChan $ \ch ->
                  case mWallNs of
                    Just _ -> writeBChan ch (TeBuildFinished rep)
                    Nothing -> writeBChan ch (TeReport rep)
                pure rep
          let handler ev
                | useBrick = onIpcEvent sanPol humanH hctx modelVar cacheVar logEvent False ev
                | otherwise = onIpcEventWithConsole sanPol console (tcGlyphSet caps) hctx modelVar cacheVar logEvent explainHoles ev >> consoleNotify console
          gate <- newPlanGate (isJust upfront)
          let gated = gatedEvent gate handler
              openWith us = openPlanGate gate handler $ do
                writeIORef unitMetaRef (Map.fromList [(puId pu, pu) | pu <- us])
                loadedDirs <- loadLocalPackageDirs planPath
                writeIORef pkgDirsRef (Map.mapKeys UnitId loadedDirs)
                planNow <- getMonotonicTimeNSec
                let pe = mkEvent 1 (fromIntegral planNow) SrcPlan ValueReported (PayloadPlanReady us)
                ges <- discoverLocalUnitGraphsFrom planPath us
                forM_ (pe : ges) $ \e -> modifyMVar_ modelVar (pure . (`applyEvent` e)) >> logEvent e
              finalizePlan mLoader = do
                mapM_ cancel mLoader
                stillClosed <- planGateClosed gate
                when stillClosed $ do
                  r <- loadPlanJson planPath
                  openWith (fromRight [] r)
          bracket (startIpcServer sockPath gated) cleanupServer $ \case
            Left ipcErr -> do
              TIO.hPutStrLn humanH (describeError (BuildrIpcError ipcErr))
              hFlush humanH
              pure (BuildInfrastructureFailure (BuildrIpcError ipcErr))
            Right serverHandle -> do
              initDims <- getTerminalDimensions
              let live = not useBrick && opLiveTui outPlan
                  runBuildCore :: Maybe (BChan TermEvent) -> IO (BuildRunResult, [Text])
                  runBuildCore mChan = do
                    let pushLoop stopFlag = do
                          stopped <- readIORef stopFlag
                          unless stopped $ do
                            m <- readMVar modelVar
                            void (snapshotReport mChan Nothing Nothing m)
                            threadDelay 80_000
                            pushLoop stopFlag
                    stopPushRef <- newIORef False
                    withAsync
                      (when (isJust mChan) (pushLoop stopPushRef))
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
                            stripKeys = ["buildr_socket", "buildr_why", "buildr_error_style", "buildr_ghc_passthrough", "buildr_ghc_reason", "buildr_real_ghc"]
                            buildrEnv =
                              ("BUILDR_SOCKET", sockPath)
                                : ("BUILDR_ERROR_STYLE", styleName)
                                : realGhcEnv
                                  <> passthroughEnv
                                  <> filter ((`notElem` stripKeys) . map toLower . fst) curEnv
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
                                , std_err = if live || useBrick then CreatePipe else Inherit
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
                                  mEc <- timeout 2_000_000 (waitForProcess ph)
                                  case mEc of
                                    Just ec -> do
                                      writeIORef childDoneRef True
                                      pure (ec, True)
                                    Nothing ->
                                      -- Leave childDoneRef False so cleanupChild sends abort signals (R-H04).
                                      pure (ExitFailure 130, True)

                              awaitBounded wasCancelled (wait cabalWorker)
                              when wasCancelled (cancel cabalWorker)
                              finalizePlan loader
                              endNs <- getMonotonicTimeNSec
                              writeIORef stopPushRef True

                              stopIpcServerReport serverHandle >>= reportIpcOnce wasCancelled
                              awaitBounded wasCancelled (wait errWorker)
                              when wasCancelled (cancel errWorker)

                              preDoneModel <- readMVar modelVar
                              deltaCache <- readMVar cacheVar
                              _ <- updateHistoryCache histPath (\disk -> pruneFor hctx preDoneModel (mergeHistoryCaches disk deltaCache))

                              let totalWallNs = fromIntegral (endNs - startNs) :: Int64
                              doneModel <- finishBuild logEvent modelVar wasCancelled code totalWallNs preDoneModel
                              summaryModel <- attachFailedStoreLogs doneModel
                              sumPath <- defaultSummaryPath
                              let curSum = summarizeBuild (hcProject hctx) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) (hcJobs hctx) totalWallNs doneModel
                              prevSum <- loadPreviousSummary sumPath (hcProject hctx)
                              let mCmpLine = fmap (\p -> T.strip (Cmp.renderComparison (compareBuilds p curSum))) prevSum
                              savePreviousSummary sumPath curSum
                              recordBuildHistory buildHistPath curSum
                              finalRep <- snapshotReport mChan (Just totalWallNs) mCmpLine summaryModel

                              unless useBrick $ do
                                if isNoOpBuild doneModel && not fullSummary && not wasCancelled
                                  then reportNoOp humanH caps hctx totalWallNs doneModel
                                  else TIO.hPutStr humanH (renderBuildReportTextWithTheme caps activeTheme finalRep)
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

                            cleanupChild (_, mHOut, mHErr, ph) = do
                              done <- readIORef childDoneRef
                              unless done $ do
                                forwardAbortSignals ph
                                void (timeout 2_000_000 (waitForProcess ph))
                              mapM_ (ignoreSync . hClose) mHOut
                              mapM_ (ignoreSync . hClose) mHErr

                            drainStderr ref h = do
                              eof <- hIsEOF h
                              unless eof $ do
                                line <- TIO.hGetLine h
                                atomicModifyIORef' ref (\xs -> (line : xs, ()))
                                drainStderr ref h

                        errBufRef <- newIORef ([] :: [Text])
                        res <-
                          bracket (createProcess cabalProc) cleanupChild $ \case
                            (_, Just hOut, mErr, ph) -> do
                              mapM_ tolerantInput (hOut : maybe [] pure mErr)
                              withAsync (mapM_ (\h -> if useBrick then drainStderr errBufRef h else forwardStderr sanPol (asciiFor (tcGlyphSet caps)) console h) mErr) $ \errWorker ->
                                withAsync (unless (isJust upfront) (deferredPlanLoaderFrom planPath planBefore openWith)) $ \loader ->
                                  withAsync (readCabalStdoutWithMeta (Just unitMetaRef) sanPol humanH gated hOut (if useBrick then ViewDashboard else viewMode) nonTtyNoteRef) $ \cabalWorker ->
                                    finalizeAndReport (if isJust upfront then Nothing else Just loader) errWorker cabalWorker ph
                            (_, Nothing, mErr, ph) -> do
                              withAsync (mapM_ (\h -> if useBrick then drainStderr errBufRef h else forwardStderr sanPol (asciiFor (tcGlyphSet caps)) console h) mErr) $ \errWorker ->
                                withAsync (unless (isJust upfront) (deferredPlanLoaderFrom planPath planBefore openWith)) $ \loader ->
                                  withAsync (pure ()) $ \noopWorker ->
                                    finalizeAndReport (if isJust upfront then Nothing else Just loader) errWorker noopWorker ph
                        errs <- reverse <$> readIORef errBufRef
                        pure (res, errs)
              if useBrick
                then do
                  chan <- newBChan 64
                  initModel <- readMVar modelVar
                  initRep <- snapshotReport Nothing Nothing Nothing initModel
                  buildDoneRef <- newIORef False
                  let runTracked = do
                        out <- runBuildCore (Just chan)
                        writeIORef buildDoneRef True
                        pure out
                  (res, errs) <- withAsync runTracked $ \buildWorker -> do
                    _ <- runUnifiedBrickUi activeTheme (tcColorDepth caps) chan (tdCols initDims) (tdRows initDims) initRep
                    done <- readIORef buildDoneRef
                    if done
                      then wait buildWorker
                      else do
                        cancel buildWorker
                        pure (BuildRunCancelled, [])
                  forM_ errs (TIO.hPutStrLn stderr . unSafeText . sanitizeLine sanPol . asciiFor (tcGlyphSet caps))
                  pure res
                else fst <$> runBuildCore Nothing

-- | Watch mode rebuilding targets continuously on change.
-- Resolves project/user configuration and separates cabal flags from targets (R-M11).
runWatch :: [String] -> IO ()
runWatch rawArgs = do
  putStrLn "=== buildr watch: continuous rebuild mode ==="
  (backend, mFallbackReason) <- selectWatchBackend "."
  case wbKind backend of
    WatchBackendFsNotify ->
      putStrLn "Watch backend: fsnotify (OS events + content-aware FNV-1a verification)."
    WatchBackendPolling ->
      let reason = maybe "" ("; fallback: " <>) mFallbackReason
       in TIO.hPutStrLn stdout ("Watch backend: polling (200 ms interval" <> reason <> ").")
  let (flagArgs, targets) = span (\a -> "-" `T.isPrefixOf` T.pack a) rawArgs
  eCfg <- resolveEffectiveConfig emptyBuildConfig
  cfgOpts <- case eCfg of
    Right resolved ->
      pure $
        BuildOpts
          (resViewMode resolved)
          (resErrorStyle resolved)
          (resKeepGoing resolved)
          (resExplainHoles resolved)
          Nothing
          Nothing
          Nothing
          Nothing
          (resThemeName resolved)
          targets
          flagArgs
          False
          True
    Left err -> do
      TIO.hPutStrLn stderr ("buildr watch: config warning: " <> describeConfigError err <> "; using defaults")
      pure (BuildOpts ViewDashboard ErrorClassic True False Nothing Nothing Nothing Nothing Nothing targets flagArgs False True)
  putStrLn ("Monitoring workspace files for targets: " <> (if null targets then "all" else unwords targets))
  let oneBuild = do
        res <- runBuild cfgOpts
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
