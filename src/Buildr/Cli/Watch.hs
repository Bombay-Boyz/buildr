-- |
-- Module      : Buildr.Cli.Watch
-- Description : Watch-mode content-aware source scanning and generation-tracked loop.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Content-aware polling snapshots and a generation-tracked watch coordinator
-- for @buildr watch@ (§18, audit F-05). Note: no OS fsnotify backend is linked
-- in this build; callers should disclose polling honestly.
module Buildr.Cli.Watch
  ( -- * Source & Ignore Predicates
    isSourceFile
  , shouldIgnoreDirectory
    -- * Legacy ModTime API (retained for compatibility)
  , scanSourceModTimes
  , hasFileChanges
    -- * Content-Aware Snapshots (audit F-05)
  , FileFingerprint (..)
  , SnapshotResult (..)
  , fnv1a64
  , fingerprintFile
  , scanSourceSnapshot
  , hasSnapshotChanges
    -- * Generation-Tracked Watch Coordinator (audit F-05)
  , WatcherConfig (..)
  , defaultWatcherConfig
  , WatcherState (..)
  , WatchBuildResult (..)
  , WatcherHandle
  , withWatcher
  , readWatcherState
  , waitForNextChange
  , runWatchLoop
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (IOException, try)
import Control.Monad (foldM, forever, unless, when)
import Data.Bits (xor)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory
  ( doesDirectoryExist
  , getFileSize
  , getModificationTime
  , listDirectory
  )
import System.Exit (ExitCode (..))
import System.FilePath ((</>), takeExtension, takeFileName)
import System.IO.Error (isDoesNotExistError)

-- | Purely checks if a file is a source or project configuration file watched by buildr (§18).
-- Includes @.hs-boot@ and @cabal.project.freeze@ (audit F-05).
isSourceFile :: FilePath -> Bool
isSourceFile fp =
  let ext = takeExtension fp
      base = takeFileName fp
  in (ext `elem` [".hs", ".lhs", ".hs-boot", ".cabal", ".toml"])
     || (base `elem` ["cabal.project", "cabal.project.local", "cabal.project.freeze", "buildr.toml"])

-- | Purely checks if a directory should be skipped during file watching (§18).
shouldIgnoreDirectory :: FilePath -> Bool
shouldIgnoreDirectory dir =
  let name = takeFileName dir
  in name `elem` [".git", "dist-newstyle", ".gemini", ".bgo", "_build", "dist", ".stack-work", "tmp"]

-- | Recursively scans for source files in a directory and records their modification timestamps (§18).
scanSourceModTimes :: FilePath -> IO (Map.Map FilePath UTCTime)
scanSourceModTimes root = do
  exists <- doesDirectoryExist root
  if not exists
    then pure Map.empty
    else go root Map.empty
  where
    go dir acc = do
      entries <- listDirectory dir
      foldM (\curAcc item -> do
        let fullPath = dir </> item
        isDir <- doesDirectoryExist fullPath
        if isDir
          then if shouldIgnoreDirectory fullPath
                 then pure curAcc
                 else go fullPath curAcc
          else if isSourceFile fullPath
                 then do
                   mtime <- getModificationTime fullPath
                   pure (Map.insert fullPath mtime curAcc)
                 else pure curAcc
        ) acc entries

-- | Purely checks if two file modification maps differ (§18).
hasFileChanges :: Map.Map FilePath UTCTime -> Map.Map FilePath UTCTime -> Bool
hasFileChanges oldMap newMap = oldMap /= newMap

-- | Content-aware fingerprint combining file size, modification time, and a
-- 64-bit FNV-1a digest so same-mtime edits are always detected (audit F-05).
data FileFingerprint = FileFingerprint
  { ffSize    :: !Integer
  , ffModTime :: !UTCTime
  , ffDigest  :: !Word64
  } deriving (Eq, Show)

-- | Explicit snapshot outcome: transient read/race errors never collapse into
-- an empty map that would corrupt the watch baseline (audit F-05).
data SnapshotResult
  = SnapshotComplete !(Map.Map FilePath FileFingerprint)
  | SnapshotIncomplete !Text
  deriving (Eq, Show)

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
      r <- try $ do
        sz1 <- getFileSize fp
        mt1 <- getModificationTime fp
        bytes <- BS.readFile fp
        sz2 <- getFileSize fp
        mt2 <- getModificationTime fp
        pure (sz1, mt1, bytes, sz2, mt2)
      case r of
        Left (ex :: IOException)
          | isDoesNotExistError ex -> pure (Right Nothing)
          | otherwise -> pure (Left ("failed reading " <> T.pack fp <> ": " <> T.pack (show ex)))
        Right (sz1, mt1, bytes, sz2, mt2)
          | sz1 == sz2 && mt1 == mt2 && fromIntegral (BS.length bytes) == sz1 ->
              pure (Right (Just (FileFingerprint sz1 mt1 (fnv1a64 bytes))))
          | otherwise -> attempt (n - 1)

-- | Recursively computes a content-aware snapshot of all watched files under @root@.
-- Reports 'SnapshotIncomplete' on directory/file errors or mid-read mutations.
scanSourceSnapshot :: FilePath -> IO SnapshotResult
scanSourceSnapshot root = do
  eExists <- try (doesDirectoryExist root) :: IO (Either IOException Bool)
  case eExists of
    Left ex -> pure (SnapshotIncomplete ("failed checking root " <> T.pack root <> ": " <> T.pack (show ex)))
    Right False -> pure (SnapshotComplete Map.empty)
    Right True -> do
      r <- go root Map.empty
      pure $ case r of
        Left err -> SnapshotIncomplete err
        Right m  -> SnapshotComplete m
  where
    go dir acc = do
      eEntries <- try (listDirectory dir) :: IO (Either IOException [FilePath])
      case eEntries of
        Left ex -> pure (Left ("failed listing " <> T.pack dir <> ": " <> T.pack (show ex)))
        Right entries -> foldM (step dir) (Right acc) entries
    step _ (Left err) _ = pure (Left err)
    step dir (Right curAcc) item = do
      let fullPath = dir </> item
      eIsDir <- try (doesDirectoryExist fullPath) :: IO (Either IOException Bool)
      case eIsDir of
        Left ex -> pure (Left ("failed inspecting " <> T.pack fullPath <> ": " <> T.pack (show ex)))
        Right True
          | shouldIgnoreDirectory fullPath -> pure (Right curAcc)
          | otherwise -> go fullPath curAcc
        Right False
          | not (isSourceFile fullPath) -> pure (Right curAcc)
          | otherwise -> do
              efp <- fingerprintFile fullPath
              pure $ case efp of
                Left err       -> Left err
                Right Nothing  -> Right curAcc
                Right (Just f) -> Right (Map.insert fullPath f curAcc)

-- | True when two content-aware snapshots differ (additions, deletions, renames, or edits).
hasSnapshotChanges :: Map.Map FilePath FileFingerprint -> Map.Map FilePath FileFingerprint -> Bool
hasSnapshotChanges a b = a /= b

-- | Timing parameters for the polling watcher and bounded debounce.
data WatcherConfig = WatcherConfig
  { wcPollIntervalUs :: !Int
  , wcDebounceUs     :: !Int
  , wcMaxDebounceUs  :: !Int
  } deriving (Eq, Show)

defaultWatcherConfig :: WatcherConfig
defaultWatcherConfig = WatcherConfig
  { wcPollIntervalUs = 200_000   -- 200 ms poll interval
  , wcDebounceUs     = 250_000   -- 250 ms quiet period
  , wcMaxDebounceUs  = 1_000_000 -- 1.0 s bounded maximum wait under continuous edits
  }

-- | Generation-tracked state updated continuously by the background capture thread.
data WatcherState = WatcherState
  { wsLastGood       :: !(Maybe (Map.Map FilePath FileFingerprint))
  , wsGen            :: !Word64
  , wsLastChangeNs   :: !Word64
  , wsFirstPendingNs :: !(Maybe Word64)
  , wsLastError      :: !(Maybe Text)
  } deriving (Eq, Show)

-- | Outcome of a single watch-mode build invocation.
data WatchBuildResult
  = WatchBuildCompleted !ExitCode
  | WatchBuildCancelled
  deriving (Eq, Show)

-- | Live handle to a background capture thread.
newtype WatcherHandle = WatcherHandle
  { whState :: MVar WatcherState
  }

-- | Updates 'WatcherState' with one scan result. Incomplete scans preserve
-- 'wsLastGood' untouched so transient errors never corrupt the baseline.
applySnapshot :: Word64 -> SnapshotResult -> WatcherState -> WatcherState
applySnapshot nowNs snap st = case snap of
  SnapshotIncomplete err ->
    st { wsLastError = Just err }
  SnapshotComplete cur -> case wsLastGood st of
    Nothing ->
      st { wsLastGood = Just cur, wsLastError = Nothing }
    Just prev
      | not (hasSnapshotChanges prev cur) ->
          st { wsLastError = Nothing }
      | otherwise ->
          let nextGen = wsGen st + 1
              firstPend = case wsFirstPendingNs st of
                Just t  -> Just t
                Nothing -> Just nowNs
          in st { wsLastGood       = Just cur
                , wsGen            = nextGen
                , wsLastChangeNs   = nowNs
                , wsFirstPendingNs = firstPend
                , wsLastError      = Nothing
                }

-- | Runs a background change-capture thread for the duration of @action@.
withWatcher :: WatcherConfig -> IO SnapshotResult -> (WatcherHandle -> IO a) -> IO a
withWatcher cfg scanner action = do
  stVar <- newMVar (WatcherState Nothing 0 0 Nothing Nothing)
  let pollOnce = do
        snap <- scanner
        nowNs <- getMonotonicTimeNSec
        modifyMVar_ stVar (pure . applySnapshot nowNs snap)
      captureLoop = forever $ do
        pollOnce
        threadDelay (max 1_000 (wcPollIntervalUs cfg))
  -- Start capture BEFORE taking the initial snapshot / running the initial build.
  withAsync captureLoop $ \_ -> do
    let handle' = WatcherHandle stVar
    -- Wait briefly for the first complete baseline (retries on SnapshotIncomplete).
    let awaitBaseline n
          | n <= (0 :: Int) = pure ()
          | otherwise = do
              st <- readMVar stVar
              case wsLastGood st of
                Just _  -> pure ()
                Nothing -> threadDelay (max 1_000 (wcPollIntervalUs cfg `div` 2)) >> awaitBaseline (n - 1)
    awaitBaseline 10
    action handle'

-- | Reads the current watcher state snapshot.
readWatcherState :: WatcherHandle -> IO WatcherState
readWatcherState = readMVar . whState

-- | Waits until a generation strictly greater than @builtGen@ has stabilized
-- past 'wcDebounceUs' or exceeded 'wcMaxDebounceUs'.
waitForNextChange :: WatcherConfig -> WatcherHandle -> Word64 -> IO Word64
waitForNextChange cfg h builtGen = go
  where
    debounceNs = fromIntegral (max 0 (wcDebounceUs cfg)) * 1_000 :: Word64
    maxDebNs   = fromIntegral (max 0 (wcMaxDebounceUs cfg)) * 1_000 :: Word64
    sleepUs    = max 1_000 (min 50_000 (wcPollIntervalUs cfg `div` 2))
    go = do
      nowNs <- getMonotonicTimeNSec
      mNext <- modifyMVar (whState h) $ \s ->
        let quietOk = nowNs - wsLastChangeNs s >= debounceNs
            maxOk   = maybe False (\t0 -> nowNs - t0 >= maxDebNs) (wsFirstPendingNs s)
        in if wsGen s > builtGen && (quietOk || maxOk)
             then pure (s { wsFirstPendingNs = Nothing }, Just (wsGen s))
             else pure (s, Nothing)
      case mNext of
        Just g  -> pure g
        Nothing -> threadDelay sleepUs >> go

-- | Race-free, serialized watch loop. Compiler failures keep watching; only
-- 'WatchBuildCancelled' terminates the loop. Edits occurring during a build
-- advance 'wsGen' above @builtGen@ and trigger an immediate debounced rebuild.
runWatchLoop
  :: WatcherConfig
  -> IO SnapshotResult
  -> IO WatchBuildResult
  -> (Text -> IO ())
  -> IO ExitCode
runWatchLoop cfg scanner runOneBuild logMsg =
  withWatcher cfg scanner $ \wh -> do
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
