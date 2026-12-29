-- |
-- Module      : Buildr.Cli.Watch
-- Description : Watch-mode content-aware source scanning and WatchBackend abstraction ().
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Content-aware snapshots and a generation-tracked watch coordinator for
-- @buildr watch@. Supports an OS event backend via
-- @System.FSNotify@ with automatic capability-probed fallback to polling.
module Buildr.Cli.Watch
  ( -- * Source & Ignore Predicates
    isSourceFile
  , shouldIgnoreDirectory

    -- * Legacy ModTime API (retained for compatibility)
  , scanSourceModTimes
  , hasFileChanges

    -- * Content-Aware Snapshots
  , FileFingerprint (..)
  , SnapshotResult (..)
  , fnv1a64
  , fingerprintFile
  , applyPathUpdate
  , scanSourceSnapshot
  , hasSnapshotChanges

    -- * Watch Backends
  , WatchBackendKind (..)
  , WatchBackend (..)
  , pollingBackend
  , fsnotifyBackend
  , selectWatchBackend

    -- * Generation-Tracked Watch Coordinator
  , WatcherConfig (..)
  , defaultWatcherConfig
  , WatcherState (..)
  , WatchBuildResult (..)
  , WatcherHandle
  , withWatcher
  , withWatcherWith
  , readWatcherState
  , waitForNextChange
  , runWatchLoop
  , runWatchLoopWith
  ) where

import Buildr.Exception (tryIO, trySync)
import Control.Concurrent (MVar, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, readMVar, swapMVar, takeMVar, threadDelay, tryPutMVar)
import Control.Concurrent.Async (withAsync)
import Control.Exception (displayException)
import Control.Monad (foldM, forever, join, unless, void, when)
import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , getFileSize
  , getModificationTime
  , listDirectory
  , pathIsSymbolicLink
  )
import System.Exit (ExitCode (..))
import System.FSNotify qualified as FSN
import System.FilePath (makeRelative, normalise, splitDirectories, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO.Error (isDoesNotExistError)

-- | Purely checks if a file is a source or project configuration file watched by buildr.
-- Includes @.hs-boot@ and @cabal.project.freeze@.
isSourceFile :: FilePath -> Bool
isSourceFile fp =
  let ext = takeExtension fp
      base = takeFileName fp
   in (ext `elem` [".hs", ".lhs", ".hs-boot", ".lhs-boot", ".cabal", ".toml"])
        || (base `elem` ["cabal.project", "cabal.project.local", "cabal.project.freeze", "buildr.toml"])

-- | Purely checks if a directory should be skipped during file watching.
shouldIgnoreDirectory :: FilePath -> Bool
shouldIgnoreDirectory dir =
  let name = takeFileName dir
   in name `elem` [".git", "dist-newstyle", ".gemini", ".bgo", "_build", "dist", ".stack-work", "tmp"]

-- | Recursively scans for source files in a directory and records their modification timestamps.
-- Guards against symlink cycles and IO errors (R-H08).
scanSourceModTimes :: FilePath -> IO (Map FilePath UTCTime)
scanSourceModTimes root = do
  eExists <- tryIO (doesDirectoryExist root)
  case eExists of
    Right True -> go Set.empty root Map.empty
    _ -> pure Map.empty
 where
  go visited dir acc = do
    eCanon <- tryIO (canonicalizePath dir)
    case eCanon of
      Left _ -> pure acc
      Right cd
        | Set.member cd visited -> pure acc
        | otherwise -> do
            eEntries <- tryIO (listDirectory dir)
            case eEntries of
              Left _ -> pure acc
              Right entries ->
                let visited' = Set.insert cd visited
                 in foldM
                      ( \curAcc item -> do
                          let fullPath = dir </> item
                          eLink <- tryIO (pathIsSymbolicLink fullPath)
                          case eLink of
                            Right True -> pure curAcc
                            Left _ -> pure curAcc
                            Right False -> do
                              eIsDir <- tryIO (doesDirectoryExist fullPath)
                              case eIsDir of
                                Right True
                                  | shouldIgnoreDirectory fullPath -> pure curAcc
                                  | otherwise -> go visited' fullPath curAcc
                                Right False
                                  | isSourceFile fullPath -> do
                                      eMt <- tryIO (getModificationTime fullPath)
                                      pure $ case eMt of
                                        Right mtime -> Map.insert fullPath mtime curAcc
                                        Left _ -> curAcc
                                _ -> pure curAcc
                      )
                      acc
                      entries

-- | Purely checks if two file modification maps differ.
hasFileChanges :: Map FilePath UTCTime -> Map FilePath UTCTime -> Bool
hasFileChanges oldMap newMap = oldMap /= newMap

-- | Content-aware fingerprint combining file size, modification time, and a
-- 64-bit FNV-1a digest so same-mtime edits are always detected.
data FileFingerprint = FileFingerprint
  { ffSize :: !Integer
  , ffModTime :: !UTCTime
  , ffDigest :: !Word64
  }
  deriving stock (Eq, Show)

-- | Explicit snapshot outcome: transient read/race errors never collapse into
-- an empty map that would corrupt the watch baseline.
data SnapshotResult
  = SnapshotComplete !(Map FilePath FileFingerprint)
  | SnapshotIncomplete !Text
  deriving stock (Eq, Show)

-- | Pure 64-bit FNV-1a content digest (zero extra dependencies).
fnv1a64 :: BS.ByteString -> Word64
fnv1a64 = BS.foldl' step 14695981039346656037
 where
  step !h !b = (h `xor` fromIntegral b) * 1099511628211

-- | Fingerprints one file, retrying up to 3 times if its size or mtime changes
-- mid-read. Returns @Right Nothing@ if the file disappeared during the scan.
fingerprintFile :: FilePath -> IO (Either Text (Maybe FileFingerprint))
fingerprintFile fp = attempt (3 :: Int)
 where
  attempt 0 = pure (Left ("file changed repeatedly during snapshot: " <> T.pack fp))
  attempt n = do
    r <- tryIO $ do
      sz1 <- getFileSize fp
      mt1 <- getModificationTime fp
      bytes <- BS.readFile fp
      sz2 <- getFileSize fp
      mt2 <- getModificationTime fp
      pure (sz1, mt1, bytes, sz2, mt2)
    case r of
      Left ex
        | isDoesNotExistError ex -> pure (Right Nothing)
        | otherwise -> pure (Left ("failed reading " <> T.pack fp <> ": " <> T.pack (displayException ex)))
      Right (sz1, mt1, bytes, sz2, mt2)
        | sz1 == sz2 && mt1 == mt2 && fromIntegral (BS.length bytes) == sz1 ->
            pure (Right (Just (FileFingerprint sz1 mt1 (fnv1a64 bytes))))
        | otherwise -> attempt (n - 1)

-- | Recursively computes a content-aware snapshot of all watched files under @root@.
-- Guards against symlink cycles (R-H08) and reports 'SnapshotIncomplete' on
-- directory/file errors or mid-read mutations.
scanSourceSnapshot :: FilePath -> IO SnapshotResult
scanSourceSnapshot root = do
  eExists <- tryIO (doesDirectoryExist root)
  case eExists of
    Left ex -> pure (SnapshotIncomplete ("failed checking root " <> T.pack root <> ": " <> T.pack (displayException ex)))
    Right False -> pure (SnapshotComplete Map.empty)
    Right True -> do
      r <- go Set.empty root Map.empty
      pure $ case r of
        Left err -> SnapshotIncomplete err
        Right m -> SnapshotComplete m
 where
  go visited dir acc = do
    eCanon <- tryIO (canonicalizePath dir)
    case eCanon of
      Left ex -> pure (Left ("failed canonicalizing " <> T.pack dir <> ": " <> T.pack (displayException ex)))
      Right cd
        | Set.member cd visited -> pure (Right acc)
        | otherwise -> do
            eEntries <- tryIO (listDirectory dir)
            case eEntries of
              Left ex -> pure (Left ("failed listing " <> T.pack dir <> ": " <> T.pack (displayException ex)))
              Right entries -> foldM (step (Set.insert cd visited) dir) (Right acc) entries
  step _ _ (Left err) _ = pure (Left err)
  step visited dir (Right curAcc) item = do
    let fullPath = dir </> item
    eLink <- tryIO (pathIsSymbolicLink fullPath)
    case eLink of
      Right True -> pure (Right curAcc)
      Left ex -> pure (Left ("failed checking symlink " <> T.pack fullPath <> ": " <> T.pack (displayException ex)))
      Right False -> do
        eIsDir <- tryIO (doesDirectoryExist fullPath)
        case eIsDir of
          Left ex -> pure (Left ("failed inspecting " <> T.pack fullPath <> ": " <> T.pack (displayException ex)))
          Right True
            | shouldIgnoreDirectory fullPath -> pure (Right curAcc)
            | otherwise -> go visited fullPath curAcc
          Right False
            | not (isSourceFile fullPath) -> pure (Right curAcc)
            | otherwise -> do
                efp <- fingerprintFile fullPath
                pure $ case efp of
                  Left err -> Left err
                  Right Nothing -> Right curAcc
                  Right (Just f) -> Right (Map.insert fullPath f curAcc)

-- | Incrementally refreshes a single changed path inside an existing snapshot,
-- avoiding a full recursive tree scan on every OS file event.
-- Handles creations, edits (including same-mtime edits via FNV-1a), deletions,
-- and directory add/delete/rename events (R-H09).
applyPathUpdate :: Map FilePath FileFingerprint -> FilePath -> IO SnapshotResult
applyPathUpdate prev fp
  | shouldIgnoreDirectory fp = pure (SnapshotComplete prev)
  | not (isSourceFile fp) = do
      eIsDir <- tryIO (doesDirectoryExist fp)
      let fpDirs = splitDirectories (normalise fp)
          isUnderDir k =
            let kDirs = splitDirectories (normalise k)
             in fpDirs == kDirs || fpDirs `isPrefixOf` kDirs
          matchingOld = Map.filterWithKey (\k _ -> isUnderDir k) prev
          withoutOld = Map.difference prev matchingOld
      case eIsDir of
        Right True -> do
          subSnap <- scanSourceSnapshot fp
          pure $ case subSnap of
            SnapshotComplete m -> SnapshotComplete (Map.union m withoutOld)
            SnapshotIncomplete err -> SnapshotIncomplete err
        _
          | not (Map.null matchingOld) -> pure (SnapshotComplete withoutOld)
          | otherwise -> pure (SnapshotComplete prev)
  | otherwise = do
      eIsDir <- tryIO (doesDirectoryExist fp)
      case eIsDir of
        Right True -> pure (SnapshotComplete (Map.delete fp prev))
        _ -> do
          efp <- fingerprintFile fp
          pure $ case efp of
            Left err -> SnapshotIncomplete err
            Right Nothing -> SnapshotComplete (Map.delete fp prev)
            Right (Just f) -> SnapshotComplete (Map.insert fp f prev)

-- | True when two content-aware snapshots differ (additions, deletions, renames, or edits).
hasSnapshotChanges :: Map FilePath FileFingerprint -> Map FilePath FileFingerprint -> Bool
hasSnapshotChanges a b = a /= b

-- | Active file-watching backend selected at runtime.
data WatchBackendKind
  = WatchBackendFsNotify
  | WatchBackendPolling
  deriving stock (Eq, Show)

-- | Abstraction over how watch-mode change capture is driven.
data WatchBackend = WatchBackend
  { wbKind :: !WatchBackendKind
  , wbRun :: !(WatcherConfig -> IO SnapshotResult -> (SnapshotResult -> IO ()) -> IO ())
  }

-- | Periodic polling backend (fallback for unsupported/network filesystems and tests).
pollingBackend :: WatchBackend
pollingBackend =
  WatchBackend
    { wbKind = WatchBackendPolling
    , wbRun = \cfg scanner emit -> forever $ do
        scanner >>= emit
        threadDelay (max 1_000 (wcPollIntervalUs cfg))
    }

-- | OS event-driven backend using @System.FSNotify@ (kqueue / inotify / ReadDirectoryChangesW).
-- Takes one full baseline scan on startup, then incrementally re-fingerprints
-- only the changed paths so 50k-file trees stay O(changed files)
-- per event; falls back to a full rescan only if an incremental update fails.
fsnotifyBackend :: FilePath -> WatchBackend
fsnotifyBackend root =
  WatchBackend
    { wbKind = WatchBackendFsNotify
    , wbRun = \_cfg scanner emit -> do
        trigger <- newEmptyMVar
        pendingVar <- newMVar Set.empty
        curSnapRef <- newIORef Nothing
        eCanonRoot <- tryIO (canonicalizePath root)
        let normalizeEvPath rawPath = do
              -- Canonicalize parent dir so deleted files still resolve symlinks (e.g., /var -> /private/var on macOS).
              eCanonDir <- tryIO (canonicalizePath (takeDirectory rawPath))
              pure $ case (eCanonRoot, eCanonDir) of
                (Right cr, Right cd) -> normalise (root </> makeRelative cr (cd </> takeFileName rawPath))
                _ -> normalise rawPath
            relevant ev =
              let p = FSN.eventPath ev
                  -- Only check subdirectories below root so projects under e.g. /tmp are never ignored.
                  relPath = case eCanonRoot of
                    Right cr -> makeRelative cr p
                    Left _ -> makeRelative root p
                  inIgnored = any shouldIgnoreDirectory (splitDirectories relPath)
               in isSourceFile p && not inIgnored
            recordAndEmitFull = do
              snap <- scanner
              case snap of
                SnapshotComplete m -> writeIORef curSnapRef (Just m)
                SnapshotIncomplete _ -> writeIORef curSnapRef Nothing
              emit snap
            applyBatch cur [] = pure (SnapshotComplete cur)
            applyBatch cur (p : ps) = do
              res <- applyPathUpdate cur p
              case res of
                SnapshotComplete next -> applyBatch next ps
                SnapshotIncomplete e -> pure (SnapshotIncomplete e)
        FSN.withManager $ \mgr -> do
          _ <- FSN.watchTree mgr root relevant $ \ev -> do
            normP <- normalizeEvPath (FSN.eventPath ev)
            modifyMVar_ pendingVar (\s -> pure $! Set.insert normP s)
            void (tryPutMVar trigger ())
          -- Take initial baseline after installing the watch so no edits are missed.
          recordAndEmitFull
          forever $ do
            takeMVar trigger
            changed <- swapMVar pendingVar Set.empty
            mCur <- readIORef curSnapRef
            case mCur of
              Nothing -> recordAndEmitFull
              Just cur -> do
                upd <- applyBatch cur (Set.toList changed)
                case upd of
                  SnapshotComplete next -> do
                    writeIORef curSnapRef (Just next)
                    emit (SnapshotComplete next)
                  SnapshotIncomplete _ ->
                    -- Recover cleanly if an event raced with a delete/dir move.
                    recordAndEmitFull
    }

-- | Capability-probes @fsnotify@ on @root@ and falls back cleanly to
-- 'pollingBackend' with an explanatory message if OS watching fails.
selectWatchBackend :: FilePath -> IO (WatchBackend, Maybe Text)
selectWatchBackend root = do
  probe <- trySync $ FSN.withManager $ \mgr ->
    join (FSN.watchTree mgr root (const False) (\_ -> pure ()))
  case probe of
    Right () -> pure (fsnotifyBackend root, Nothing)
    Left ex -> pure (pollingBackend, Just (T.pack (displayException ex)))

-- | Timing parameters for the watcher and bounded debounce.
data WatcherConfig = WatcherConfig
  { wcPollIntervalUs :: !Int
  , wcDebounceUs :: !Int
  , wcMaxDebounceUs :: !Int
  }
  deriving stock (Eq, Show)

defaultWatcherConfig :: WatcherConfig
defaultWatcherConfig =
  WatcherConfig
    { wcPollIntervalUs = 200_000 -- 200 ms poll interval
    , wcDebounceUs = 250_000 -- 250 ms quiet period
    , wcMaxDebounceUs = 1_000_000 -- 1.0 s bounded maximum wait under continuous edits
    }

-- | Generation-tracked state updated continuously by the background capture thread.
data WatcherState = WatcherState
  { wsLastGood :: !(Maybe (Map FilePath FileFingerprint))
  , wsGen :: !Word64
  , wsLastChangeNs :: !Word64
  , wsFirstPendingNs :: !(Maybe Word64)
  , wsLastError :: !(Maybe Text)
  }
  deriving stock (Eq, Show)

-- | Outcome of a single watch-mode build invocation.
data WatchBuildResult
  = WatchBuildCompleted !ExitCode
  | WatchBuildCancelled
  deriving stock (Eq, Show)

-- | Live handle to a background capture thread.
newtype WatcherHandle = WatcherHandle
  { whState :: MVar WatcherState
  }

-- | Updates 'WatcherState' with one scan result. Incomplete scans preserve
-- 'wsLastGood' untouched so transient errors never corrupt the baseline.
applySnapshot :: Word64 -> SnapshotResult -> WatcherState -> WatcherState
applySnapshot nowNs snap st = case snap of
  SnapshotIncomplete err ->
    st{wsLastError = Just err}
  SnapshotComplete cur -> case wsLastGood st of
    Nothing ->
      st{wsLastGood = Just cur, wsLastError = Nothing}
    Just prev
      | not (hasSnapshotChanges prev cur) ->
          st{wsLastError = Nothing}
      | otherwise ->
          let nextGen = wsGen st + 1
              firstPend = case wsFirstPendingNs st of
                Just t -> Just t
                Nothing -> Just nowNs
           in st
                { wsLastGood = Just cur
                , wsGen = nextGen
                , wsLastChangeNs = nowNs
                , wsFirstPendingNs = firstPend
                , wsLastError = Nothing
                }

-- | Runs a background change-capture thread using the chosen 'WatchBackend'.
withWatcherWith :: WatchBackend -> WatcherConfig -> IO SnapshotResult -> (WatcherHandle -> IO a) -> IO a
withWatcherWith backend cfg scanner action = do
  stVar <- newMVar (WatcherState Nothing 0 0 Nothing Nothing)
  let emit snap = do
        nowNs <- getMonotonicTimeNSec
        modifyMVar_ stVar (\s -> pure $! applySnapshot nowNs snap s)
  withAsync (wbRun backend cfg scanner emit) $ \_ -> do
    let handle' = WatcherHandle stVar
    let awaitBaseline n
          | n <= (0 :: Int) = pure ()
          | otherwise = do
              st <- readMVar stVar
              case wsLastGood st of
                Just _ -> pure ()
                Nothing -> threadDelay (max 1_000 (wcPollIntervalUs cfg `div` 2)) >> awaitBaseline (n - 1)
    awaitBaseline 10
    action handle'

-- | Runs a background change-capture thread using 'pollingBackend'.
withWatcher :: WatcherConfig -> IO SnapshotResult -> (WatcherHandle -> IO a) -> IO a
withWatcher = withWatcherWith pollingBackend

-- | Reads the current watcher state snapshot.
readWatcherState :: WatcherHandle -> IO WatcherState
readWatcherState = readMVar . whState

-- | Waits until a generation strictly greater than @builtGen@ has stabilized
-- past 'wcDebounceUs' or exceeded 'wcMaxDebounceUs'.
waitForNextChange :: WatcherConfig -> WatcherHandle -> Word64 -> IO Word64
waitForNextChange cfg h builtGen = go
 where
  debounceNs = fromIntegral (max 0 (wcDebounceUs cfg)) * 1_000 :: Word64
  maxDebNs = fromIntegral (max 0 (wcMaxDebounceUs cfg)) * 1_000 :: Word64
  sleepUs = max 1_000 (min 50_000 (wcPollIntervalUs cfg `div` 2))
  go = do
    nowNs <- getMonotonicTimeNSec
    mNext <- modifyMVar (whState h) $ \s ->
      let quietOk = nowNs - wsLastChangeNs s >= debounceNs
          maxOk = maybe False (\t0 -> nowNs - t0 >= maxDebNs) (wsFirstPendingNs s)
       in if wsGen s > builtGen && (quietOk || maxOk)
            then pure (s{wsFirstPendingNs = Nothing}, Just (wsGen s))
            else pure (s, Nothing)
    case mNext of
      Just g -> pure g
      Nothing -> threadDelay sleepUs >> go

-- | Race-free, serialized watch loop over a chosen 'WatchBackend'.
runWatchLoopWith ::
  WatchBackend ->
  WatcherConfig ->
  IO SnapshotResult ->
  IO WatchBuildResult ->
  (Text -> IO ()) ->
  IO ExitCode
runWatchLoopWith backend cfg scanner runOneBuild logMsg =
  withWatcherWith backend cfg scanner $ \wh -> do
    g0 <- wsGen <$> readWatcherState wh
    firstRes <- runOneBuild
    case firstRes of
      WatchBuildCancelled -> pure (ExitFailure 130)
      WatchBuildCompleted _ -> loop wh g0
 where
  loop wh builtGen = do
    nextGen <- waitForNextChange cfg wh builtGen
    when (nextGen > builtGen) $ logMsg "Change detected. Rebuilding..."
    res <- runOneBuild
    case res of
      WatchBuildCancelled -> pure (ExitFailure 130)
      WatchBuildCompleted _ -> do
        st <- readWatcherState wh
        unless (maybe True T.null (wsLastError st)) $
          maybe (pure ()) (\e -> logMsg ("Warning: snapshot incomplete (" <> e <> "); retrying")) (wsLastError st)
        loop wh nextGen

-- | Race-free, serialized watch loop using 'pollingBackend'.
runWatchLoop ::
  WatcherConfig ->
  IO SnapshotResult ->
  IO WatchBuildResult ->
  (Text -> IO ()) ->
  IO ExitCode
runWatchLoop = runWatchLoopWith pollingBackend
