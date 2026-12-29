{-# LANGUAGE DeriveGeneric #-}

-- |
-- Module      : Buildr.History
-- Description : History cache types, median computation, and honest estimate heuristics.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure history cache and estimate calculation engine:
--   * Median calculation over last 10 builds (total and sort-based).
--   * Overrun threshold detection (1.5x usual time).
--   * Honest labeling: always tagged as estimate (~ / est.).
--   * Persistent XDG cache loading and saving.
module Buildr.History
  ( -- * Keys and Cache Entries
    historyCacheFormatVersion
  , HistoryKey (..)
  , ModuleTimingHistory (..)
  , HistoryCache (..)

    -- * Pure Computations
  , emptyHistoryCache
  , insertTiming
  , pruneHistory
  , maxHistoryEntries
  , computeUsualTime
  , computeMedianAbsoluteError
  , computeMedianAbsolutePercentageError
  , countHistoricalOverruns
  , isOverrun
  , formatOverrun
  , getSlowestModules
  , getHeaviestModules

    -- * Persistence
  , defaultHistoryPath
  , loadHistoryCache
  , loadHistoryCacheReport
  , saveHistoryCache
  , updateHistoryCache
  , mergeHistoryCaches
  , writeFileAtomic
  ) where

import Buildr.Error (describePersistError)
import Buildr.Exception (renderException, trySync)
import Buildr.Lock (defaultLockBudgetUs, withFileLockOrError)
import Buildr.Utf8 (writeFileAtomic)
import Data.Aeson (FromJSON (..), FromJSONKey, ToJSON (..), ToJSONKey, eitherDecodeStrict, encode, object, withObject, (.:), (.=))
import Data.ByteString qualified as BS
import Data.Foldable1 qualified as F1
import Data.Int (Int64)
import Data.List (sort, sortBy)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import System.Directory (XdgDirectory (..), copyFile, doesFileExist, getXdgDirectory)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Bumped when the key/schema shape changes; older caches are ignored (v2 adds 'hkJobs').
historyCacheFormatVersion :: Int
historyCacheFormatVersion = 2

-- | Composite key uniquely indexing build history.
-- 'hkJobs' isolates concurrency contexts; 'Nothing' never matches 'Just'.
data HistoryKey = HistoryKey
  { hkProjectPath :: !FilePath
  , hkUnitId :: !Text
  , hkModule :: !Text
  , hkGhcVersion :: !Text
  , hkCabalVersion :: !Text
  , hkOptLevel :: !Text
  , hkJobs :: !(Maybe Int)
  }
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON HistoryKey
instance FromJSON HistoryKey
instance ToJSONKey HistoryKey
instance FromJSONKey HistoryKey

-- | Rolling history of reported times and allocations for a module.
data ModuleTimingHistory = ModuleTimingHistory
  { mthDurationsMs :: ![Int64]
  , mthAllocBytes :: ![Int64]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ModuleTimingHistory
instance FromJSON ModuleTimingHistory

-- | The in-memory cache mapping history keys to their rolling timing measurements.
newtype HistoryCache = HistoryCache
  { hcEntries :: Map HistoryKey ModuleTimingHistory
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON HistoryCache where
  toJSON (HistoryCache m) =
    object
      [ "formatVersion" .= historyCacheFormatVersion
      , "entries" .= m
      ]

instance FromJSON HistoryCache where
  parseJSON = withObject "HistoryCache" $ \o -> do
    ver <- o .: "formatVersion"
    if (ver :: Int) /= historyCacheFormatVersion
      then fail ("unsupported history cache formatVersion " <> show ver <> " (expected " <> show historyCacheFormatVersion <> ")")
      else HistoryCache <$> o .: "entries"

-- | Creates an empty history cache.
emptyHistoryCache :: HistoryCache
emptyHistoryCache = HistoryCache Map.empty

-- | Records a new duration and allocation for a module, capping history at 10 entries.
insertTiming :: HistoryKey -> Int64 -> Int64 -> HistoryCache -> HistoryCache
insertTiming key durationMs allocBytes (HistoryCache m) =
  let updateHistory = \case
        Nothing ->
          Just (ModuleTimingHistory [durationMs] [allocBytes])
        Just (ModuleTimingHistory ds as) ->
          let newDs = take 10 (durationMs : ds)
              newAs = take 10 (allocBytes : as)
           in Just (ModuleTimingHistory newDs newAs)
   in HistoryCache (Map.alter updateHistory key m)

-- | Keeps the history bounded (audit E3). For the project and toolchain
-- just built, entries for modules that no longer exist are dropped; then, if
-- the cache still holds more than 'maxHistoryEntries' keys, @sameBuild@ entries
-- are prioritized and the total is strictly capped at 'maxHistoryEntries'.
-- Samples per key are already capped at 10.
pruneHistory :: (HistoryKey -> Bool) -> (HistoryKey -> Bool) -> HistoryCache -> HistoryCache
pruneHistory sameBuild stillExists (HistoryCache m) =
  let kept = Map.filterWithKey (\k _ -> not (sameBuild k) || stillExists k) m
      capped
        | Map.size kept <= maxHistoryEntries = kept
        | otherwise =
            let (curr, others) = Map.partitionWithKey (\k _ -> sameBuild k) kept
                keepCurr = Map.fromList (take maxHistoryEntries (Map.toAscList curr))
                room = max 0 (maxHistoryEntries - Map.size keepCurr)
                keepOthers = Map.fromList (take room (Map.toAscList others))
             in Map.union keepCurr keepOthers
   in HistoryCache capped

maxHistoryEntries :: Int
maxHistoryEntries = 50000

-- | Computes the median duration in milliseconds across recent runs.
-- Uses the average of the two middle values (overflow-safe via 'Integer') for
-- even-length histories. Total and returns 'Nothing' if no history is recorded.
computeUsualTime :: HistoryKey -> HistoryCache -> Maybe Int64
computeUsualTime key (HistoryCache m) = do
  entry <- Map.lookup key m
  medianInt64 (mthDurationsMs entry)

medianInt64 :: [Int64] -> Maybe Int64
medianInt64 [] = Nothing
medianInt64 xs =
  let sorted = sort xs
      len = length sorted
      mid = len `div` 2
   in if odd len
        then case drop mid sorted of
          (v : _) -> Just v
          [] -> Nothing
        else case drop (mid - 1) sorted of
          (lo : hi : _) -> Just (fromIntegral ((toInteger lo + toInteger hi) `div` 2))
          _ -> Nothing

-- | Checks if observed duration is slower than usual (> 1.5x median).
isOverrun :: Int64 -> Int64 -> Bool
isOverrun observedMs usualMs =
  observedMs > (usualMs * 3) `div` 2

-- | Formats overrun description honestly as "+Xs vs usual".
formatOverrun :: Int64 -> Int64 -> Text
formatOverrun observedMs usualMs =
  let diffSec = fromIntegral (max 0 (observedMs - usualMs)) / (1000.0 :: Double)
   in "+" <> T.pack (show (round diffSec :: Int)) <> "s vs usual"

-- | Retrieves the slowest modules by median execution time in descending order.
getSlowestModules :: HistoryCache -> [(HistoryKey, Int64)]
getSlowestModules cache@(HistoryCache m) =
  let pairs = Map.toList m
      withMedian = [(k, med) | (k, _) <- pairs, Just med <- [computeUsualTime k cache]]
   in sortBy (comparing (Down . snd)) withMedian

-- | Pure helper returning chronological rolling-origin forecast errors
-- (predict each run @k >= 1@ from the median of strictly prior runs @0..k-1@).
-- 'mthDurationsMs' is stored newest-first, so we reverse before walking.
rollingOriginPairs :: ModuleTimingHistory -> [(Int64, Int64)]
rollingOriginPairs entry =
  case reverse (mthDurationsMs entry) of
    [] -> []
    [_] -> []
    (d0 : ds) -> go [d0] ds
 where
  go _ [] = []
  go prior (actual : rest) =
    let predMs = fromMaybe 0 (medianInt64 prior)
     in (actual, predMs) : go (actual : prior) rest

medianOf :: [Double] -> Maybe Double
medianOf [] = Nothing
medianOf xs =
  let s = sort xs
      len = length s
      mid = len `div` 2
   in if odd len
        then case drop mid s of
          (v : _) -> Just v
          [] -> Nothing
        else case drop (mid - 1) s of
          (lo : hi : _) -> Just ((lo + hi) / 2.0)
          _ -> Nothing

-- | Computes out-of-sample rolling-origin Median Absolute Error (MAE in ms)
-- across all modules with at least 2 recorded runs ( B6).
computeMedianAbsoluteError :: HistoryCache -> Maybe Double
computeMedianAbsoluteError (HistoryCache m) =
  medianOf
    [ fromIntegral (abs (actual - predMs))
    | entry <- Map.elems m
    , (actual, predMs) <- rollingOriginPairs entry
    ]

-- | Computes out-of-sample rolling-origin Median Absolute Percentage Error
-- (MAPE, 0.0% to 100+%) across all modules with >= 2 runs ( B6).
computeMedianAbsolutePercentageError :: HistoryCache -> Maybe Double
computeMedianAbsolutePercentageError (HistoryCache m) =
  medianOf
    [ (fromIntegral (abs (actual - predMs)) / max 1.0 (fromIntegral predMs :: Double)) * 100.0
    | entry <- Map.elems m
    , (actual, predMs) <- rollingOriginPairs entry
    ]

-- | Counts the total number of historical module runs exceeding the 1.5x usual time overrun threshold.
countHistoricalOverruns :: HistoryCache -> Int
countHistoricalOverruns cache@(HistoryCache m) =
  length
    [ ()
    | (k, entry) <- Map.toList m
    , Just usual <- [computeUsualTime k cache]
    , d <- mthDurationsMs entry
    , isOverrun d usual
    ]

-- | Retrieves the heaviest modules by peak reported allocation in descending order.
getHeaviestModules :: HistoryCache -> [(HistoryKey, Int64)]
getHeaviestModules (HistoryCache m) =
  let pairs = Map.toList m
      withMaxAlloc = [(k, F1.maximum ne) | (k, entry) <- pairs, Just ne <- [NE.nonEmpty (mthAllocBytes entry)]]
   in sortBy (comparing (Down . snd)) withMaxAlloc

-- | Returns the default persistent history file path ($XDG_CACHE_HOME/buildr/history.json).
defaultHistoryPath :: IO FilePath
defaultHistoryPath = do
  dir <- getXdgDirectory XdgCache "buildr"
  pure (dir </> "history.json")

-- | Combines two history caches, keeping up to 10 most recent samples per key
-- with samples from @delta@ placed ahead of @base@.
mergeHistoryCaches :: HistoryCache -> HistoryCache -> HistoryCache
mergeHistoryCaches (HistoryCache base) (HistoryCache delta) =
  let combine (ModuleTimingHistory dsNew asNew) (ModuleTimingHistory dsOld asOld) =
        ModuleTimingHistory (take 10 (dsNew <> dsOld)) (take 10 (asNew <> asOld))
   in HistoryCache (Map.unionWith combine delta base)

data LoadStatus a
  = LoadMissing
  | LoadOk !a
  | LoadCorrupt !Text
  | LoadReadError !Text

loadHistoryStatus :: FilePath -> IO (LoadStatus HistoryCache)
loadHistoryStatus path = do
  exists <- doesFileExist path
  if not exists
    then pure LoadMissing
    else do
      res <- trySync (BS.readFile path)
      case res of
        Left ex -> pure (LoadReadError (renderException ex))
        Right content -> case eitherDecodeStrict content of
          Left err -> pure (LoadCorrupt (T.pack err))
          Right cache -> pure (LoadOk cache)

-- | Loads the history cache from disk, returning any corruption/read warning
-- explicitly so callers never silently discard corrupt caches.
loadHistoryCacheReport :: FilePath -> IO (HistoryCache, Maybe Text)
loadHistoryCacheReport path = do
  st <- loadHistoryStatus path
  case st of
    LoadMissing -> pure (emptyHistoryCache, Nothing)
    LoadOk cache -> pure (cache, Nothing)
    LoadReadError msg ->
      pure (emptyHistoryCache, Just ("failed to read history cache " <> T.pack path <> ": " <> msg))
    LoadCorrupt err ->
      pure (emptyHistoryCache, Just ("corrupt history cache " <> T.pack path <> " (" <> err <> ")"))

-- | Loads the history cache from disk, reporting corruption warnings to @stderr@.
loadHistoryCache :: FilePath -> IO HistoryCache
loadHistoryCache path = do
  (cache, mWarn) <- loadHistoryCacheReport path
  case mWarn of
    Just w -> hPutStrLn stderr ("buildr: " <> T.unpack w)
    Nothing -> pure ()
  pure cache

-- | Persists the history cache atomically under a cross-process lock.
saveHistoryCache :: FilePath -> HistoryCache -> IO (Either Text ())
saveHistoryCache path cache = do
  res <- withFileLockOrError defaultLockBudgetUs path (writeFileAtomic path (encode cache))
  pure $ case res of
    Left err -> Left (describePersistError err)
    Right () -> Right ()

-- | Atomically reads the latest history cache from disk, applies @transform@,
-- and writes the result back under a cross-process lock so concurrent builds
-- never clobber each other's timings. Refuses to overwrite on read errors,
-- and backs up corrupt caches to @.corrupt@ before writing fresh data (R-M13).
updateHistoryCache :: FilePath -> (HistoryCache -> HistoryCache) -> IO (Either Text ())
updateHistoryCache path transform = do
  res <- withFileLockOrError defaultLockBudgetUs path $ do
    st <- loadHistoryStatus path
    case st of
      LoadReadError msg -> do
        hPutStrLn stderr ("buildr: refusing to overwrite unreadable history cache " <> path <> ": " <> T.unpack msg)
        pure (Left msg)
      LoadCorrupt err -> do
        let backup = path <> ".corrupt"
        _ <- trySync (copyFile path backup)
        hPutStrLn stderr ("buildr: backed up corrupt history cache (" <> T.unpack err <> ") to " <> backup)
        writeFileAtomic path (encode (transform emptyHistoryCache))
        pure (Right ())
      LoadMissing -> do
        writeFileAtomic path (encode (transform emptyHistoryCache))
        pure (Right ())
      LoadOk existing -> do
        writeFileAtomic path (encode (transform existing))
        pure (Right ())
  pure $ case res of
    Left err -> Left (describePersistError err)
    Right inner -> inner
