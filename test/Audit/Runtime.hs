{-# LANGUAGE CPP #-}
-- |
-- Module      : Audit.Runtime
-- Description : Audit regression tests (Audit.Runtime).
module Audit.Runtime
  ( prop_outputPlanJsonStdoutIsolated
  , resolveSiblingTestBin
  , runJsonStdoutIsolationTests
  , prop_validateTraceTargetsNormalises
  , runPerRunTraceFileTests
  , runIpcDrainAndErrorTests
  , runAtomicPersistenceTests
  , runCancellationClosureTests
  , runWatchRaceTests
  , runWindowsRuntimeTests
  ) where

import Buildr.Cli
import Buildr.Compare
import Buildr.Core
import Buildr.Exception ( ignoreSync, trySync )
import Buildr.History
import Buildr.Ipc
import Buildr.Lock ( withFileLockOrError )
#if !defined(mingw32_HOST_OS)
import Buildr.Lock ( LockResult (..), withFileLockTimeout )
#endif
import Buildr.Signal
import Buildr.Cli.Build ( BuildRunResult (..), OutputPlan (..), makeOutputPlan, runBuildResultToExitCode )
import Buildr.Cli.Tui ( consoleClear, consolePrintAbove, newLiveConsole )
import Buildr.Terminal.Sanitize ( SanitizePolicy (SgrOnly), sanitize )
import Buildr.Cli.Watch
  ( FileFingerprint (..)
  , SnapshotResult (..)
  , WatchBackend (wbKind)
  , WatchBackendKind (..)
  , WatchBuildResult (..)
  , WatcherConfig (..)
  , WatcherState (..)
  , applyPathUpdate
  , readWatcherState
  , runWatchLoop
  , runWatchLoopWith
  , scanSourceSnapshot
  , selectWatchBackend
  , withWatcher
  )
import Control.Concurrent ( forkIO, threadDelay )
import Control.Concurrent.MVar ( newEmptyMVar, newMVar, putMVar, swapMVar, takeMVar )
import Control.Exception ( bracket, throwIO )
import Control.Monad ( filterM, forM, forM_, replicateM, unless )
import qualified Data.ByteString.Char8 as BSC8
import Data.IORef
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Maybe ( isJust, isNothing, mapMaybe )
import qualified Data.Map.Strict as Map
import GHC.Clock ( getMonotonicTimeNSec )
import System.Directory
    ( createDirectoryIfMissing,
      doesDirectoryExist,
      doesFileExist,
      findExecutable,
      getModificationTime,
      getTemporaryDirectory,
      listDirectory,
      removeDirectoryRecursive,
      removeFile,
      setModificationTime )
import System.Environment ( getExecutablePath, getEnvironment )
import System.Exit ( ExitCode (..) )
import System.FilePath ( takeDirectory, (</>) )
import System.IO ( IOMode (..), hClose, hFlush, openFile, stderr, stdout )
import System.Process ( CreateProcess (..), proc, readCreateProcessWithExitCode )
#if !defined(mingw32_HOST_OS)
import System.IO ( hGetLine )
import System.Posix.Files ( ownerExecuteMode, ownerModes, ownerReadMode, setFileMode, unionFileModes )
import System.Posix.Signals ( sigKILL, signalProcess )
import System.Posix.User ( getRealUserID )
import System.Process ( StdStream (..), createProcess, getPid, waitForProcess )
import qualified Data.ByteString.Lazy.Char8 as BSLC8
#else
import Buildr.Terminal ( enableVirtualTerminalProcessing )
import System.Process ( createProcess )
#endif
import System.Timeout ( timeout )
import Test.QuickCheck

-- | F-01: OutputPlan isolates --json - strictly onto stdout while disabling
-- live TUI and routing human output to stderr.
prop_outputPlanJsonStdoutIsolated :: Property
prop_outputPlanJsonStdoutIsolated =
  forAll (elements [ViewGraph, ViewDashboard, ViewZen, ViewMosaic, ViewPlain, ViewLinear]) $ \mode ->
  forAll (arbitrary :: Gen Bool) $ \outIsTty ->
  forAll (elements [Nothing, Just "trace.jsonl", Just "-"]) $ \sink ->
    let plan = makeOutputPlan sink mode outIsTty
    in if sink == Just "-"
         then opJsonStdout plan .&&. opHumanHandle plan === stderr .&&. not (opLiveTui plan)
         else not (opJsonStdout plan)
           .&&. opHumanHandle plan === stdout
           .&&. opLiveTui plan === (outIsTty && mode /= ViewPlain)

-- | Shared helper locating a companion buildr binary built alongside @buildr-test@.
resolveSiblingTestBin :: String -> IO (Maybe FilePath)
resolveSiblingTestBin name = do
  exe <- getExecutablePath
  -- .../buildr-0.1.0.0/t/buildr-test/build/buildr-test/buildr-test -> .../buildr-0.1.0.0
  let distBase = takeDirectory (takeDirectory (takeDirectory (takeDirectory (takeDirectory exe))))
      sibling = distBase </> "x" </> name </> "build" </> name </> name
  hasSibling <- doesFileExist sibling
  if hasSibling then pure (Just sibling) else findExecutable name

-- | F-01: LiveConsole writes exclusively to its parameterized Handle, and
-- real `buildr build --json -` invocations emit strictly valid JSONL on stdout
-- across success, no-op, and failure (with human output on stderr).
runJsonStdoutIsolationTests :: IO Bool
runJsonStdoutIsolationTests = do
  tmpBase <- getTemporaryDirectory
  nonce <- getMonotonicTimeNSec
  let work = tmpBase </> ("buildr-f01-test-" <> show nonce)
  bracket
    (createDirectoryIfMissing True work >> pure work)
    (\dir -> removeDirectoryRecursive dir)
    $ \dir -> do
      -- 1. Verify LiveConsole routes exclusively to its target Handle
      let lcLog = dir </> "live-console.log"
      h <- openFile lcLog WriteMode
      console <- newLiveConsole h
      consolePrintAbove console (sanitize SgrOnly "f01-human-line")
      consoleClear console
      hClose h
      lcTxt <- TIO.readFile lcLog
      let lcOk = "f01-human-line" `T.isInfixOf` lcTxt

      -- 2. End-to-end check when buildr & buildr-ghc binaries are present
      mBuildr <- resolveSiblingTestBin "buildr"
      mWrapper <- resolveSiblingTestBin "buildr-ghc"
      e2eOk <- case (mBuildr, mWrapper) of
        (Just buildrBin, Just wrapperBin) -> runJsonStdoutE2E dir buildrBin wrapperBin
        _ -> pure True
      unless (lcOk && e2eOk) $
        putStrLn ("  F-01 json-stdout isolation failed: lcOk=" <> show lcOk <> " e2eOk=" <> show e2eOk)
      pure (lcOk && e2eOk)
  where
    runJsonStdoutE2E dir buildrBin wrapperBin = do
      let proj = dir </> "proj"
          cacheDir = dir </> "cache"
      createDirectoryIfMissing True (proj </> "src")
      createDirectoryIfMissing True cacheDir
      writeFile (proj </> "demo.cabal") $ unlines
        [ "cabal-version: 3.0"
        , "name: demo"
        , "version: 0.1.0.0"
        , "library"
        , "  exposed-modules: A"
        , "  hs-source-dirs: src"
        , "  build-depends: base"
        , "  default-language: Haskell2010"
        ]
      writeFile (proj </> "src" </> "A.hs") "module A where\na :: Int\na = 1\n"
      curEnv <- getEnvironment
      let curPath = maybe "" id (lookup "PATH" curEnv)
          binPath = takeDirectory buildrBin <> ":" <> takeDirectory wrapperBin <> ":" <> curPath
          envVars = [ ("PATH", binPath)
                    , ("XDG_CACHE_HOME", cacheDir)
                    ] <> filter (\(k, _) -> k `notElem` ["PATH", "XDG_CACHE_HOME"]) curEnv
          runBuildr args = readCreateProcessWithExitCode
            ((proc buildrBin args) { cwd = Just proj, env = Just envVars }) ""

      -- Success build with --view plain --json -
      (c1, out1, err1) <- runBuildr ["build", "--view", "plain", "--json", "-"]
      let ok1 = c1 == ExitSuccess && validJsonlStream BuildSuccess out1 && not (null err1)

      -- No-op build with --json -
      (c2, out2, err2) <- runBuildr ["build", "--json", "-"]
      let ok2 = c2 == ExitSuccess && validJsonlStream BuildSuccess out2 && "up to date" `isInfixStr` err2

      -- Failure build with --json -
      writeFile (proj </> "src" </> "A.hs") "module A where\na :: Int\na = \"bad\"\n"
      (c3, out3, err3) <- runBuildr ["build", "--json", "-"]
      let ok3 = c3 /= ExitSuccess && validJsonlStream BuildFailed out3 && not (null err3)

      unless (ok1 && ok2 && ok3) $ do
        putStrLn ("  F-01 E2E failed: ok1=" <> show ok1 <> " ok2=" <> show ok2 <> " ok3=" <> show ok3)
        putStrLn ("    run1=" <> show (c1, take 300 out1, take 300 err1))
        putStrLn ("    run2=" <> show (c2, take 300 out2, take 300 err2))
        putStrLn ("    run3=" <> show (c3, take 300 out3, take 300 err3))
      pure (ok1 && ok2 && ok3)

    validJsonlStream expectedOutcome rawOut =
      let ls = filter (not . BSC8.null . BSC8.strip) (BSC8.lines (TE.encodeUtf8 (T.pack rawOut)))
          evs = mapMaybe decodeEventLine ls
          noEsc = not ('\ESC' `elem` rawOut)
          endsDone = case reverse evs of
            (e:_) -> case eventPayload e of
              PayloadBuildDone out _ _ -> out == expectedOutcome
              _                        -> False
            [] -> False
      in not (null ls) && length evs == length ls && noEsc && endsDone

    isInfixStr sub str = T.isInfixOf (T.pack sub) (T.pack str)

-- | F-02: validateTraceTargets rejects identical normalised paths and allows
-- distinct paths or single sinks.
prop_validateTraceTargetsNormalises :: Property
prop_validateTraceTargetsNormalises =
  forAll (elements ["trace.jsonl", "logs/build.jsonl", "-"]) $ \base ->
    let dup = if base == "-" then "-" else "./" <> base
        okDup = case validateTraceTargets (Just base) (Just dup) of
          Left (ConfigDuplicateTraceSink _ _) -> True
          _                                   -> False
        okDiff = validateTraceTargets (Just base) (Just (base <> ".other")) == Right ()
        okOne  = validateTraceTargets (Just base) Nothing == Right ()
              && validateTraceTargets Nothing (Just base) == Right ()
    in okDup .&&. okDiff .&&. okOne

-- | F-02: --record / --json FILE open in WriteMode per run (no concatenated
-- seq=1..N streams across runs) and CLI rejects duplicate normalised sinks.
runPerRunTraceFileTests :: IO Bool
runPerRunTraceFileTests = do
  let cliRejectsDup = case partitionCliArgs False ["build", "--record", "t.jsonl", "--json", "./t.jsonl"] of
        InvokeFailure msg -> "Duplicate trace sink" `T.isInfixOf` msg
        _                 -> False
      cliRejectsEq = case partitionCliArgs False ["build", "--record=t.jsonl", "--json=t.jsonl"] of
        InvokeFailure msg -> "Duplicate trace sink" `T.isInfixOf` msg
        _                 -> False
      cliAllowsDistinct = case partitionCliArgs False ["build", "--record", "t.jsonl", "--json", "-"] of
        InvokeCommand (CmdBuild _) -> True
        _                          -> False

  tmpBase <- getTemporaryDirectory
  nonce <- getMonotonicTimeNSec
  let work = tmpBase </> ("buildr-f02-test-" <> show nonce)
  e2eOk <- bracket
    (createDirectoryIfMissing True work >> pure work)
    (\dir -> removeDirectoryRecursive dir)
    $ \dir -> do
      mBuildr <- resolveSiblingTestBin "buildr"
      mWrapper <- resolveSiblingTestBin "buildr-ghc"
      case (mBuildr, mWrapper) of
        (Just buildrBin, Just wrapperBin) -> do
          let proj = dir </> "proj"
              cacheDir = dir </> "cache"
          createDirectoryIfMissing True (proj </> "src")
          createDirectoryIfMissing True cacheDir
          writeFile (proj </> "demo.cabal") $ unlines
            [ "cabal-version: 3.0"
            , "name: demo"
            , "version: 0.1.0.0"
            , "library"
            , "  exposed-modules: A"
            , "  hs-source-dirs: src"
            , "  build-depends: base"
            , "  default-language: Haskell2010"
            ]
          writeFile (proj </> "src" </> "A.hs") "module A where\na :: Int\na = 1\n"
          curEnv <- getEnvironment
          let curPath = maybe "" id (lookup "PATH" curEnv)
              binPath = takeDirectory buildrBin <> ":" <> takeDirectory wrapperBin <> ":" <> curPath
              envVars = [ ("PATH", binPath)
                        , ("XDG_CACHE_HOME", cacheDir)
                        ] <> filter (\(k, _) -> k `notElem` ["PATH", "XDG_CACHE_HOME"]) curEnv
              runBuildr args = readCreateProcessWithExitCode
                ((proc buildrBin args) { cwd = Just proj, env = Just envVars }) ""

          -- Run twice with --record and --json FILE to verify truncation / single seq=1..N stream
          (c1, _, _) <- runBuildr ["build", "--view", "plain", "--record", "trace.jsonl", "--json", "events.jsonl"]
          (c2, _, _) <- runBuildr ["build", "--view", "plain", "--record", "trace.jsonl", "--json", "events.jsonl"]
          (cDup, _, errDup) <- runBuildr ["build", "--record", "trace.jsonl", "--json", "./trace.jsonl"]

          recOk <- checkTraceSeq (proj </> "trace.jsonl")
          jsonOk <- checkTraceSeq (proj </> "events.jsonl")
          let dupExitOk = cDup /= ExitSuccess && "Duplicate trace sink" `T.isInfixOf` T.pack errDup
              ok = c1 == ExitSuccess && c2 == ExitSuccess && recOk && jsonOk && dupExitOk
          unless ok $
            putStrLn ("  F-02 E2E failed: c1=" <> show c1 <> " c2=" <> show c2 <> " recOk=" <> show recOk <> " jsonOk=" <> show jsonOk <> " dupExitOk=" <> show dupExitOk)
          pure ok
        _ -> pure True

  let ok = cliRejectsDup && cliRejectsEq && cliAllowsDistinct && e2eOk
  unless ok $
    putStrLn ("  F-02 tests failed: cliRejectsDup=" <> show cliRejectsDup <> " cliRejectsEq=" <> show cliRejectsEq <> " cliAllowsDistinct=" <> show cliAllowsDistinct <> " e2eOk=" <> show e2eOk)
  pure ok
  where
    checkTraceSeq path = do
      raw <- BSC8.readFile path
      let ls = filter (not . BSC8.null . BSC8.strip) (BSC8.lines raw)
          evs = mapMaybe decodeEventLine ls
          seqs = map eventSeq evs
          expected = [1 .. fromIntegral (length evs)]
      pure (not (null evs) && length evs == length ls && seqs == expected)

-- | F-03 & F-04: Graceful IPC worker drain under concurrent client bursts,
-- bounded timeout cancellation for hung clients (without recording spurious
-- failures), idempotent stop reports, and callback exception observation.
runIpcDrainAndErrorTests :: IO Bool
runIpcDrainAndErrorTests = do
  let step s = putStrLn ("  [F-03/F-04] " <> s) >> hFlush stdout
  -- 1. 16 concurrent clients x 25 events each, immediate stopIpcServerReport
  step "drain: starting"
  okDrain <- withSessionEndpoint "f03-drain" $ \path -> do
    countRef <- newIORef (0 :: Int)
    srvE <- startIpcServer path (\_ -> threadDelay 200 >> atomicModifyIORef' countRef (\n -> (n + 1, ())))
    case srvE of
      Left e -> putStrLn ("  F-03 drain server start failed: " <> show e) >> pure False
      Right srv -> do
        dones <- replicateM 16 newEmptyMVar
        clientErrs <- newIORef ([] :: [String])
        forM_ (zip [1 :: Int ..] dones) $ \(cid, done) -> forkIO $ do
          eClient <- openIpcClient path
          case eClient of
            Right cl -> do
              forM_ [1 :: Int .. 25] $ \k -> do
                r <- sendIpcClient cl (mkEvent 0 (fromIntegral k) SrcGhc ValueObserved (PayloadUnitStarted (UnitId (T.pack ("u-" <> show cid)))))
                case r of
                  Right () -> pure ()
                  Left err -> atomicModifyIORef' clientErrs (\es -> (("send " <> show cid <> "/" <> show k <> ": " <> show err) : es, ()))
              closeIpcClient cl
            Left err -> atomicModifyIORef' clientErrs (\es -> (("open " <> show cid <> ": " <> show err) : es, ()))
          putMVar done ()
        mapM_ takeMVar dones
        step "drain: clients done, stopping server"
        rep1 <- stopIpcServerReport srv
        rep2 <- stopIpcServerReport srv   -- idempotent second stop
        step "drain: server stopped"
        delivered <- readIORef countRef
        errs <- readIORef clientErrs
        let ok = null errs
              && delivered == 400
              && isAccepted (isrStats rep1) == 400
              && isrForcedCancels rep1 == 0
              && null (isrWorkerFailures rep1)
              && rep1 == rep2
        unless ok $
          putStrLn ("  F-03 burst drain failed: delivered=" <> show delivered <> " clientErrs=" <> show errs <> " rep=" <> show rep1)
        pure ok

  -- 2. Hung client triggers bounded timeout cancel without spurious WorkerExit failure
  step "hung: starting"
  okHung <- withSessionEndpoint "f03-hung" $ \path -> do
    got <- newEmptyMVar
    srvE <- startIpcServer path (\_ -> putMVar got ())
    case srvE of
      Left e -> putStrLn ("  F-03 hung server start failed: " <> show e) >> pure False
      Right srv -> do
        eClient <- openIpcClient path
        case eClient of
          Left e -> do
            _ <- stopIpcServerReport srv
            putStrLn ("  F-03 hung client open failed: " <> show e)
            pure False
          Right cl -> do
            _ <- sendIpcClient cl (mkEvent 1 100 SrcGhc ValueObserved (PayloadUnitStarted "hung"))
            _ <- timeout 2000000 (takeMVar got)
            step "hung: stopping server with 50ms timeout"
            rep <- stopIpcServerWithTimeout 50_000 srv
            step "hung: server stopped, closing client"
            closeIpcClient cl
            let ok = isrForcedCancels rep == 1 && null (isrWorkerFailures rep)
            unless ok $
              putStrLn ("  F-03 hung cancel failed: rep=" <> show rep)
            pure ok

  -- 3. Callback exception surfaces as WorkerCallbackFailed
  step "cbfail: starting"
  okCbFail <- withSessionEndpoint "f04-cbfail" $ \path -> do
    srvE <- startIpcServer path (\_ -> throwIO (userError "trace write disk full"))
    case srvE of
      Left e -> putStrLn ("  F-04 cbfail server start failed: " <> show e) >> pure False
      Right srv -> do
        eClient <- openIpcClient path
        case eClient of
          Left e -> do
            _ <- stopIpcServerReport srv
            putStrLn ("  F-04 cbfail client open failed: " <> show e)
            pure False
          Right cl -> do
            _ <- sendIpcClient cl (mkEvent 1 100 SrcGhc ValueObserved (PayloadUnitStarted "boom"))
            closeIpcClient cl
            rep <- stopIpcServerReport srv
            let hasCbFail = any (\case
                  WorkerCallbackFailed msg -> "trace write disk full" `T.isInfixOf` msg
                  _                        -> False) (isrWorkerFailures rep)
                ok = hasCbFail && isrForcedCancels rep == 0
            unless ok $
              putStrLn ("  F-04 callback failure test failed: rep=" <> show rep)
            pure ok

  pure (okDrain && okHung && okCbFail)
  where
    withSessionEndpoint :: String -> (FilePath -> IO Bool) -> IO Bool
    withSessionEndpoint tag action = do
      dirE <- createPrivateSessionDir
      case dirE of
        Left e -> putStrLn ("  " <> tag <> " session dir failed: " <> show e) >> pure False
        Right dir ->
          bracket (pure dir) removeDirectoryRecursive (action . sessionEndpoint)

-- | F-21: Atomic locked persistence for History and BuildSummary, deterministic
-- maxHistoryEntries cap (even when sameBuild alone exceeds it), and corrupt
-- cache warning reporting.
runAtomicPersistenceTests :: IO Bool
runAtomicPersistenceTests = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> "buildr-f21-test"
  bracket (createDirectoryIfMissing True dir >> pure dir) removeDirectoryRecursive $ \d -> do
    let histPath = d </> "history.json"
        sumPath  = d </> "builds.json"
    -- 1. 8 concurrent history updates preserve all 8 keys
    donesH <- replicateM 8 newEmptyMVar
    forM_ (zip [1 :: Int ..] donesH) $ \(i, done) -> forkIO $ do
      let key = HistoryKey d "u1" ("Mod" <> T.pack (show i)) "9.10.3" "3.16" "-O1" (Just 4)
      _ <- updateHistoryCache histPath (insertTiming key (fromIntegral i * 10) (fromIntegral i * 100))
      putMVar done ()
    mapM_ takeMVar donesH
    loadedH <- loadHistoryCache histPath
    let okHist = Map.size (hcEntries loadedH) == 8

    -- 2. 8 concurrent summary saves preserve all 8 projects
    donesS <- replicateM 8 newEmptyMVar
    forM_ (zip [1 :: Int ..] donesS) $ \(i, done) -> forkIO $ do
      let proj = d </> ("proj-" <> show i)
          s = summarizeBuild proj "9.10.3" "3.16" "-O1" (Just 4) 1000000 initialModel
      savePreviousSummary sumPath s
      putMVar done ()
    mapM_ takeMVar donesS
    loadedSums <- forM [1 :: Int .. 8] $ \i -> loadPreviousSummary sumPath (d </> ("proj-" <> show i))
    let okSums = all isJust loadedSums

    -- 3. Deterministic maxHistoryEntries cap even when sameBuild alone exceeds it
    let bigEntries = Map.fromList
          [ (HistoryKey d "u1" ("M" <> T.pack (show i)) "9.10.3" "3.16" "-O1" (Just 4), ModuleTimingHistory [1] [10])
          | i <- [1 .. maxHistoryEntries + 50]
          ]
        pruned = pruneHistory (const True) (const True) (HistoryCache bigEntries)
        okCap = Map.size (hcEntries pruned) == maxHistoryEntries

    -- 4. Corrupt history cache reports explicit warning
    let corruptPath = d </> "corrupt.json"
    BSC8.writeFile corruptPath "{not valid json"
    (emptyC, mWarn) <- loadHistoryCacheReport corruptPath
    let okCorrupt = Map.null (hcEntries emptyC) && isJust mWarn

    -- 5. No leftover temp files and no .lock directories (advisory .lock files are regular files kept on POSIX)
    entries <- listDirectory d
    let okClean = not (any (\f -> ".tmp" `T.isInfixOf` T.pack f) entries)
    lockDirs <- filterM (\f -> if ".lock" `T.isSuffixOf` T.pack f then doesDirectoryExist (d </> f) else pure False) entries
    let okNoLockDirs = null lockDirs

    -- 6. H-02: withFileLockOrError uncontended succeeds; cross-process flock
    --    contention returns LockTimeout/PersistLockTimeout at budget 0; SIGKILL
    --    of the holding process releases the lock immediately (no stale window).
    let lockTarget = d </> "h02-target.json"
    eUncontended <- withFileLockOrError 100_000 lockTarget (pure (7 :: Int))
    let okUncontended = eUncontended == Right 7
#if !defined(mingw32_HOST_OS)
    mPy <- findExecutable "python3"
    (okTimeout0, okSigkill, okMultiProc) <- case mPy of
      Nothing -> pure (True, True, True)
      Just py -> do
        let lockFile = lockTarget <> ".lock"
            holdScript = "import fcntl, sys; f=open(sys.argv[1],'a+'); fcntl.flock(f, fcntl.LOCK_EX); print('LOCKED', flush=True); sys.stdin.read()"
        (_, Just hOut, _, ph) <- createProcess (proc py ["-c", holdScript, lockFile])
          { std_in = CreatePipe, std_out = CreatePipe }
        ready <- hGetLine hOut
        r0 <- withFileLockTimeout 0 lockTarget (pure ())
        e0 <- withFileLockOrError 0 lockTarget (pure ())
        let t0Ok = ready == "LOCKED"
                && r0 == LockTimeout lockFile
                && e0 == Left (PersistLockTimeout lockFile 0)
        -- SIGKILL holder while it holds the exclusive flock
        mPid <- getPid ph
        mapM_ (signalProcess sigKILL) mPid
        _ <- waitForProcess ph
        rAfter <- withFileLockTimeout 1_000_000 lockTarget (pure (42 :: Int))
        let skOk = rAfter == Acquired 42
        -- 32 concurrent OS processes doing locked read-modify-write on a counter
        -- while a separate holder is SIGKILLed while owning the flock
        let ctrPath = d </> "counter.txt"
            ctrLock = ctrPath <> ".lock"
            incScript = "import fcntl, os, sys\np, lp = sys.argv[1], sys.argv[2]\nwith open(lp, 'a+') as lf:\n  fcntl.flock(lf, fcntl.LOCK_EX)\n  n = int(open(p).read()) if os.path.exists(p) else 0\n  with open(p, 'w') as f: f.write(str(n+1))\n"
        (_, Just kOut, _, kPh) <- createProcess (proc py ["-c", holdScript, ctrLock])
          { std_in = CreatePipe, std_out = CreatePipe }
        kReady <- hGetLine kOut
        procs <- forM [1 :: Int .. 32] $ \_ -> do
          (_, _, _, cph) <- createProcess (proc py ["-c", incScript, ctrPath, ctrLock])
          pure cph
        threadDelay 20_000
        mKPid <- getPid kPh
        mapM_ (signalProcess sigKILL) mKPid
        _ <- waitForProcess kPh
        codes <- mapM waitForProcess procs
        finalTxt <- TIO.readFile ctrPath
        let mpOk = kReady == "LOCKED" && all (== ExitSuccess) codes && T.strip finalTxt == "32"
        -- Fault injection: read-only directory must preserve existing good file
        uid <- getRealUserID
        roOk <- if uid == 0
          then pure True
          else do
            let roDir = d </> "ro-cache"
                roTarget = roDir </> "good.json"
            createDirectoryIfMissing True roDir
            BSLC8.writeFile roTarget "{\"ok\":true}\n"
            setFileMode roDir (ownerReadMode `unionFileModes` ownerExecuteMode)
            eWrite <- trySync (writeFileAtomic roTarget "{\"corrupt\":true}\n")
            setFileMode roDir ownerModes
            preserved <- BSLC8.readFile roTarget
            pure (either (const True) (const False) eWrite && preserved == "{\"ok\":true}\n")
        pure (t0Ok, skOk, mpOk && roOk)
#else
    let (okTimeout0, okSigkill, okMultiProc) = (True, True, True)
#endif

    let ok = okHist && okSums && okCap && okCorrupt && okClean && okNoLockDirs
          && okUncontended && okTimeout0 && okSigkill && okMultiProc
    unless ok $
      putStrLn ("  F-21/H-02 failed: hist=" <> show okHist <> " sums=" <> show okSums
                <> " cap=" <> show okCap <> " corrupt=" <> show okCorrupt <> " clean=" <> show okClean
                <> " noLockDirs=" <> show okNoLockDirs <> " uncontended=" <> show okUncontended
                <> " timeout0=" <> show okTimeout0 <> " sigkill=" <> show okSigkill
                <> " multiProc=" <> show okMultiProc)
    pure ok

-- | F-06: Single-layer cancellation model settlement, invariants, summary
-- wording, and BuildRunResult exit-code mapping.
runCancellationClosureTests :: IO Bool
runCancellationClosureTests = do
  let base = foldEvents initialModel
        [ mkEvent 1 1000 SrcPlan ValueReported
            (PayloadPlanReady [ PlanUnit "u1" "pkg1" "0.1" "lib" StyleLocal [] Nothing
                              , PlanUnit "u2" "pkg2" "0.1" "lib" StyleLocal [] Nothing ])
        , mkEvent 2 2000 SrcGhc ValueObserved (PayloadUnitStarted "u1")
        , mkEvent 3 3000 SrcGhc ValueObserved (PayloadModuleStarted "u1" "A" 1 2 "src/A.hs" "A.o" (Just "not compiled"))
        , mkEvent 4 4000 SrcGhc ValueObserved (PayloadModuleFinished "u1" "A")
        , mkEvent 5 5000 SrcGhc ValueObserved (PayloadModuleStarted "u1" "B" 2 2 "src/B.hs" "B.o" (Just "not compiled"))
        , mkEvent 6 6000 SrcGhc ValueObserved (PayloadUnitStarted "u2")
        , mkEvent 7 7000 SrcGhc ValueObserved (PayloadUnitCompleted "u2" 0)
        ]
      cancelled = markModelCancelled base
      summaryCancel = renderSummaryBlock cancelled 5000000000
      failedNoMod = foldEvents initialModel
        [ mkEvent 1 1000 SrcBuildr ValueDerived (PayloadBuildDone BuildFailed (BuildCounts 0 0 0 0 0) 1000000) ]
      summaryFail = renderSummaryBlock failedNoMod 1000000
      ok = bmOutcome cancelled == Just BuildCancelled
        && bmBusySlots cancelled == 0
        && checkModelInvariants cancelled
        && (uiStatus <$> Map.lookup "u1" (bmUnits cancelled)) == Just UnitStopped
        && (uiStatus <$> Map.lookup "u2" (bmUnits cancelled)) == Just (UnitCompleted 0)
        && "CANCELLED" `T.isInfixOf` summaryCancel
        && "Build was cancelled" `T.isInfixOf` summaryCancel
        && not ("Build completed cleanly." `T.isInfixOf` summaryCancel)
        && not ("Build completed cleanly." `T.isInfixOf` summaryFail)
        && runBuildResultToExitCode (BuildCompleted ExitSuccess) == ExitSuccess
        && runBuildResultToExitCode BuildRunCancelled == ExitFailure 130
        && runBuildResultToExitCode (BuildInfrastructureFailure (BuildrConfigError (ConfigInvalidOption "x"))) == ExitFailure 2
  unless ok $
    putStrLn ("  F-06 failed: cancelled=" <> show (bmOutcome cancelled) <> " inv=" <> show (checkModelInvariants cancelled))
  pure ok

-- | F-05: Deterministic watch-mode tests covering initial-build edit,
-- mid-rebuild edit, hand-off race, same-mtime content edit, incomplete scan
-- recovery, compiler-failure survival, cancellation cleanup, and isSourceFile.
runWatchRaceTests :: IO Bool
runWatchRaceTests = do
  let okPred = isSourceFile "src/Foo.hs-boot" && isSourceFile "cabal.project.freeze"
  -- 1. Same-mtime content edit detected by FNV-1a content digest
  tmp <- getTemporaryDirectory
  let dir = tmp </> "buildr-f05-test"
  okSameMtime <- bracket (createDirectoryIfMissing True dir >> pure dir) removeDirectoryRecursive $ \d -> do
    let f = d </> "A.hs"
    BSC8.writeFile f "module A where x = 1\n"
    t0 <- getModificationTime f
    r1 <- scanSourceSnapshot d
    BSC8.writeFile f "module A where x = 2\n"
    setModificationTime f t0
    r2 <- scanSourceSnapshot d
    pure $ case (r1, r2) of
      (SnapshotComplete s1, SnapshotComplete s2) -> s1 /= s2
      _                                          -> False

  -- 2. Incomplete scan preserves baseline and clears error on recovery
  let mkSnap :: Int -> Map.Map FilePath FileFingerprint
      mkSnap r = Map.singleton "src/A.hs" (FileFingerprint 10 (read "2026-01-01 00:00:00 UTC") (fromIntegral r))
      cfg = WatcherConfig { wcPollIntervalUs = 5_000, wcDebounceUs = 15_000, wcMaxDebounceUs = 60_000 }
  snapVar <- newMVar (SnapshotComplete (mkSnap 1))
  okRecover <- withWatcher cfg (takeMVar snapVar >>= \s -> putMVar snapVar s >> pure s) $ \wh -> do
    st0 <- readWatcherState wh
    _ <- swapMVar snapVar (SnapshotIncomplete "transient EACCES")
    threadDelay 20_000
    stErr <- readWatcherState wh
    _ <- swapMVar snapVar (SnapshotComplete (mkSnap 2))
    threadDelay 20_000
    stRec <- readWatcherState wh
    pure (wsLastGood st0 == Just (mkSnap 1)
          && wsLastGood stErr == Just (mkSnap 1)
          && isJust (wsLastError stErr)
          && wsLastGood stRec == Just (mkSnap 2)
          && wsGen stRec > wsGen st0
          && isNothing (wsLastError stRec))

  -- 3. Initial-build edit, mid-rebuild/hand-off edit, compiler failure survives,
  --    and WatchBuildCancelled terminates cleanly with ExitFailure 130.
  revRef <- newIORef (0 :: Int)
  errRef <- newIORef False
  buildCountRef <- newIORef (0 :: Int)
  let scanner = do
        injectErr <- atomicModifyIORef' errRef (\b -> (False, b))
        if injectErr
          then pure (SnapshotIncomplete "transient EACCES")
          else SnapshotComplete . mkSnap <$> readIORef revRef
      builder = do
        n <- atomicModifyIORef' buildCountRef (\k -> (k + 1, k + 1))
        case n of
          1 -> do
            writeIORef errRef True
            threadDelay 10_000
            writeIORef revRef 1
            pure (WatchBuildCompleted (ExitFailure 1))
          2 -> do
            threadDelay 10_000
            writeIORef revRef 2
            pure (WatchBuildCompleted ExitSuccess)
          _ -> pure WatchBuildCancelled
  exitC <- runWatchLoop cfg scanner builder (\_ -> pure ())
  builds <- readIORef buildCountRef
  let okLoop = builds == 3 && exitC == ExitFailure 130

  -- 4. M-10: Exercise selectWatchBackend + incremental single-path updates on real file edits
  fsnRoot <- (</> "buildr-fsn-test") <$> getTemporaryDirectory
  createDirectoryIfMissing True fsnRoot
  let fsnFile = fsnRoot </> "Mod.hs"
      fsnAdded = fsnRoot </> "Added.hs"
  okFsn <- bracket (pure fsnRoot) (ignoreSync . removeDirectoryRecursive) $ \_ -> do
    TIO.writeFile fsnFile "module Mod where\nx = 1\n"
    -- 4a. Direct incremental create -> same-mtime edit -> delete check
    r0 <- scanSourceSnapshot fsnRoot
    okInc <- case r0 of
      SnapshotIncomplete _ -> pure False
      SnapshotComplete s0 -> do
        TIO.writeFile fsnAdded "module Added where\ny = 1\n"
        r1 <- applyPathUpdate s0 fsnAdded
        t0 <- getModificationTime fsnAdded
        TIO.writeFile fsnAdded "module Added where\ny = 2\n"
        setModificationTime fsnAdded t0
        r2 <- case r1 of
          SnapshotComplete s1 -> applyPathUpdate s1 fsnAdded
          e                   -> pure e
        removeFile fsnAdded
        r3 <- case r2 of
          SnapshotComplete s2 -> applyPathUpdate s2 fsnAdded
          e                   -> pure e
        pure $ case (r1, r2, r3) of
          (SnapshotComplete s1, SnapshotComplete s2, SnapshotComplete s3) ->
            Map.member fsnAdded s1 && s1 /= s2 && not (Map.member fsnAdded s3) && s3 == s0
          _ -> False
    -- 4b. Live fsnotifyBackend must actually run when probe succeeds, and must NOT re-scan the whole tree on edit
    (backend, mFallback) <- selectWatchBackend fsnRoot
    scanCountRef <- newIORef (0 :: Int)
    let countedScan = do
          atomicModifyIORef' scanCountRef (\k -> (k + 1, ()))
          scanSourceSnapshot fsnRoot
    fsnBuilds <- newIORef (0 :: Int)
    let fsnBuild = do
          n <- atomicModifyIORef' fsnBuilds (\k -> (k + 1, k + 1))
          case n of
            1 -> do
              _ <- forkIO $ do
                threadDelay 80_000
                TIO.writeFile fsnFile "module Mod where\nx = 2\n"
              pure (WatchBuildCompleted ExitSuccess)
            _ -> pure WatchBuildCancelled
    mRes <- timeout 5_000_000 (runWatchLoopWith backend cfg countedScan fsnBuild (\_ -> pure ()))
    nb <- readIORef fsnBuilds
    nScans <- readIORef scanCountRef
    let kindOk = case mFallback of
          Nothing -> wbKind backend == WatchBackendFsNotify && nScans == 1
          Just _  -> wbKind backend == WatchBackendPolling
    pure (okInc && kindOk && mRes == Just (ExitFailure 130) && nb == 2)

  let ok = okPred && okSameMtime && okRecover && okLoop && okFsn
  unless ok $
    putStrLn ("  F-05/M-10 failed: pred=" <> show okPred <> " sameMtime=" <> show okSameMtime
              <> " recover=" <> show okRecover <> " loop=" <> show (okLoop, builds, exitC)
              <> " fsn=" <> show okFsn)
  pure ok

-- | M-07 / M-09: Verifies 64 concurrent IPC clients (Unix sockets on POSIX,
-- Named Pipes with owner-only SECURITY_ATTRIBUTES on Windows), random session
-- directory uniqueness, VT initialization safety, and Job Object execution.
runWindowsRuntimeTests :: IO Bool
runWindowsRuntimeTests = do
  -- 1. Session directory uniqueness (covers Windows PID + clock + 128-bit random nonce)
  eD1 <- createPrivateSessionDir
  eD2 <- createPrivateSessionDir
  dirOk <- case (eD1, eD2) of
    (Right d1, Right d2) -> do
      ignoreSync (removeDirectoryRecursive d1)
      ignoreSync (removeDirectoryRecursive d2)
      pure (d1 /= d2)
    _ -> pure False

  -- 2. 64 concurrent IPC clients x 10 events each = 640 accepted, 0 failures/forced cancels
  let nClients = 64 :: Int
      nEvents  = 10 :: Int
  eSess <- createPrivateSessionDir
  ipcOk <- case eSess of
    Left _ -> pure False
    Right sessDir -> bracket (pure sessDir) (ignoreSync . removeDirectoryRecursive) $ \_ -> do
      let endpoint = sessionEndpoint sessDir
      seenRef <- newIORef (Map.empty :: Map.Map T.Text Int)
      let onEv ev = case eventPayload ev of
            PayloadModuleStarted _ (ModuleName m) _ _ _ _ _ ->
              let cidTxt = T.takeWhile (/= '.') m
               in atomicModifyIORef' seenRef (\mp -> (Map.insertWith (+) cidTxt 1 mp, ()))
            _ -> pure ()
      eSrv <- startIpcServer endpoint onEv
      case eSrv of
        Left _ -> pure False
        Right srv -> do
          dones <- forM [1 .. nClients] $ \cid -> do
            doneVar <- newEmptyMVar
            _ <- forkIO $ do
              res <- bracket (openIpcClient endpoint) (\e -> either (const (pure ())) closeIpcClient e) $ \case
                Left _ -> pure False
                Right cl -> do
                  oks <- forM [1 .. nEvents] $ \k -> do
                    let ev = mkEvent (fromIntegral k) 0 SrcGhc ValueObserved
                               (PayloadModuleStarted "u1" (ModuleName ("M" <> T.pack (show cid) <> "." <> T.pack (show k))) k nEvents "src/M.hs" "M.o" Nothing)
                    either (const False) (const True) <$> sendIpcClient cl ev
                  pure (and oks)
              putMVar doneVar res
            pure doneVar
          clientResults <- mapM takeMVar dones
          rep <- stopIpcServerReport srv
          seen <- readIORef seenRef
          let st = isrStats rep
              missing = [ "M" <> T.pack (show cid) | cid <- [1 .. nClients], Map.findWithDefault 0 ("M" <> T.pack (show cid)) seen /= nEvents ]
              ok = and clientResults
                && isAccepted st == nClients * nEvents
                && isMalformed st == 0
                && isOversized st == 0
                && null (isrWorkerFailures rep)
                && isrForcedCancels rep == 0
          unless ok $
            putStrLn ("  M-07 ipc64 failure: oks=" <> show (length (filter id clientResults)) <> "/" <> show nClients
                      <> " stats=" <> show st
                      <> " cbTotal=" <> show (sum (Map.elems seen))
                      <> " missing=" <> show (map (\k -> (k, Map.findWithDefault 0 k seen)) missing)
                      <> " workerFailures=" <> show (isrWorkerFailures rep)
                      <> " forcedCancels=" <> show (isrForcedCancels rep))
          pure ok

  -- 3. Platform-specific VT mode & Job Object descendant-kill check on Windows
#if defined(mingw32_HOST_OS)
  vtOk <- either (const False) (const True) <$> trySync enableVirtualTerminalProcessing
  jobOk <- fmap (either (const False) id) $ trySync $ do
    tmpDir <- getTemporaryDirectory
    let pidFile = tmpDir </> "buildr-job-grandchild.pid"
        psScript =
          "$c = Start-Process -FilePath cmd.exe -ArgumentList '/c','ping -n 60 127.0.0.1 >nul' -PassThru -WindowStyle Hidden; "
          <> "Set-Content -Path '" <> pidFile <> "' -Value $c.Id; "
          <> "Start-Sleep -Seconds 60"
    pidStr <- bracket (pure pidFile) (ignoreSync . removeFile) $ \_ -> do
      (_, _, _, ph) <- createProcess
        (proc "powershell.exe" ["-NoProfile", "-NonInteractive", "-Command", psScript])
          { use_process_jobs = False }
      -- Closing the job handle when withKillOnCloseJob returns must kill both parent and grandchild.
      withKillOnCloseJob ph $ do
        let awaitPidFile n
              | n <= (0 :: Int) = pure ""
              | otherwise = do
                  ex <- doesFileExist pidFile
                  if ex
                    then do
                      eTxt <- trySync (readFile pidFile)
                      let trimmed = either (const "") (filter (`elem` ['0' .. '9'])) eTxt
                      if null trimmed then threadDelay 100_000 >> awaitPidFile (n - 1) else pure trimmed
                    else threadDelay 100_000 >> awaitPidFile (n - 1)
        awaitPidFile 300
    if null pidStr
      then putStrLn "  M-07 job test: grandchild PID file never appeared" >> pure False
      else do
        -- Wait up to 6s for OS teardown of the grandchild process.
        let awaitGone n
              | n <= (0 :: Int) = putStrLn ("  M-07 job test: grandchild PID " <> pidStr <> " still alive") >> pure False
              | otherwise = do
                  (_, out, _) <- readCreateProcessWithExitCode (proc "tasklist" ["/FI", "PID eq " <> pidStr, "/NH"]) ""
                  if pidStr `notElem` words out
                    then pure True
                    else threadDelay 100_000 >> awaitGone (n - 1)
        awaitGone 60
#else
  let vtOk = True
      jobOk = True
#endif

  let ok = dirOk && ipcOk && vtOk && jobOk
  unless ok $
    putStrLn ("  M-07 runtime failed: dir=" <> show dirOk <> " ipc64=" <> show ipcOk
              <> " vt=" <> show vtOk <> " job=" <> show jobOk)
  pure ok

