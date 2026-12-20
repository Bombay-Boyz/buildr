{-# LANGUAGE DeriveGeneric #-}
-- |
-- Module      : Buildr.History
-- Description : History cache types, median computation, and honest estimate heuristics.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure history cache and estimate calculation engine satisfying §10.3:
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
  , withFileLock
  , writeFileAtomic
  ) where

import Buildr.Exception (renderException, trySync)
import Buildr.Utf8 (LockResult (..), defaultLockBudgetUs, withFileLock, withFileLockTimeout, writeFileAtomic)
import qualified Data.List.NonEmpty as NE
import Data.Aeson (FromJSON (..), ToJSON (..), ToJSONKey, FromJSONKey, (.:), (.=), eitherDecodeStrict, encode, object, withObject)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.List (sort, sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Directory (XdgDirectory (..), doesFileExist, getXdgDirectory)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Bumped when the key/schema shape changes; older caches are ignored (v2 adds 'hkJobs').
historyCacheFormatVersion :: Int
historyCacheFormatVersion = 2

-- | Composite key uniquely indexing build history per §10.3 & Dashboard Rev 1.2.
-- 'hkJobs' isolates concurrency contexts; 'Nothing' never matches 'Just'.
data HistoryKey = HistoryKey
  { hkProjectPath  :: !FilePath
  , hkUnitId       :: !Text
  , hkModule       :: !Text
  , hkGhcVersion   :: !Text
  , hkCabalVersion :: !Text
  , hkOptLevel     :: !Text
  , hkJobs         :: !(Maybe Int)
  } deriving (Eq, Ord, Show, Generic)

instance ToJSON HistoryKey
instance FromJSON HistoryKey
instance ToJSONKey HistoryKey
instance FromJSONKey HistoryKey

-- | Rolling history of reported times and allocations for a module.
data ModuleTimingHistory = ModuleTimingHistory
  { mthDurationsMs :: ![Int64]
  , mthAllocBytes  :: ![Int64]
  } deriving (Eq, Show, Generic)

instance ToJSON ModuleTimingHistory
instance FromJSON ModuleTimingHistory

-- | The in-memory cache mapping history keys to their rolling timing measurements.
newtype HistoryCache = HistoryCache
  { hcEntries :: Map HistoryKey ModuleTimingHistory
  } deriving (Eq, Show, Generic)

instance ToJSON HistoryCache where
  toJSON (HistoryCache m) = object
    [ "formatVersion" .= historyCacheFormatVersion
    , "entries"       .= m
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

-- | Keeps the history bounded (audit E3, F-21). For the project and toolchain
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
-- Total and returns Nothing if no history is recorded.
computeUsualTime :: HistoryKey -> HistoryCache -> Maybe Int64
computeUsualTime key (HistoryCache m) = do
  entry <- Map.lookup key m
  let ds = mthDurationsMs entry
  case ds of
    [] -> Nothing
    _  ->
      let sorted = sort ds
          len = length sorted
          mid = len `div` 2
      in case drop mid sorted of
           (medianVal:_) -> Just medianVal
           []            -> Nothing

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
      withMedian = [ (k, med) | (k, _) <- pairs, Just med <- [computeUsualTime k cache] ]
  in sortBy (comparing (Down . snd)) withMedian

-- | Pure helper returning chronological rolling-origin forecast errors
-- (predict each run @k >= 1@ from the median of strictly prior runs @0..k-1@).
-- 'mthDurationsMs' is stored newest-first, so we reverse before walking.
rollingOriginPairs :: ModuleTimingHistory -> [(Int64, Int64)]
rollingOriginPairs entry =
  case reverse (mthDurationsMs entry) of
    []       -> []
    [_]      -> []
    (d0:ds)  -> go [d0] ds
  where
    upperMedian xs =
      let s = sort xs
      in case drop (length s `div` 2) s of
           (v:_) -> v
           []    -> 0
    go _ [] = []
    go prior (actual:rest) =
      let predMs = upperMedian prior
      in (actual, predMs) : go (actual : prior) rest

medianOf :: [Double] -> Maybe Double
medianOf [] = Nothing
medianOf xs =
  let s = sort xs
  in case drop (length s `div` 2) s of
       (v:_) -> Just v
       []    -> Nothing

-- | Computes out-of-sample rolling-origin Median Absolute Error (MAE in ms)
-- across all modules with at least 2 recorded runs (audit F-07, §5 B6, §10.3).
computeMedianAbsoluteError :: HistoryCache -> Maybe Double
computeMedianAbsoluteError (HistoryCache m) =
  medianOf [ fromIntegral (abs (actual - predMs))
           | entry <- Map.elems m
           , (actual, predMs) <- rollingOriginPairs entry
           ]

-- | Computes out-of-sample rolling-origin Median Absolute Percentage Error
-- (MAPE, 0.0% to 100+%) across all modules with >= 2 runs (audit F-07, §5 B6).
computeMedianAbsolutePercentageError :: HistoryCache -> Maybe Double
computeMedianAbsolutePercentageError (HistoryCache m) =
  medianOf [ (fromIntegral (abs (actual - predMs)) / max 1.0 (fromIntegral predMs :: Double)) * 100.0
           | entry <- Map.elems m
           , (actual, predMs) <- rollingOriginPairs entry
           ]

-- | Counts the total number of historical module runs exceeding the 1.5x usual time overrun threshold (§10.3).
countHistoricalOverruns :: HistoryCache -> Int
countHistoricalOverruns cache@(HistoryCache m) =
  length [ ()
         | (k, entry) <- Map.toList m
         , Just usual <- [computeUsualTime k cache]
         , d <- mthDurationsMs entry
         , isOverrun d usual
         ]

-- | Retrieves the heaviest modules by peak reported allocation in descending order.
getHeaviestModules :: HistoryCache -> [(HistoryKey, Int64)]
getHeaviestModules (HistoryCache m) =
  let pairs = Map.toList m
      withMaxAlloc = [ (k, maximum ne) | (k, entry) <- pairs, Just ne <- [NE.nonEmpty (mthAllocBytes entry)] ]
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

-- | Loads the history cache from disk, returning any corruption/read warning
-- explicitly so callers never silently discard corrupt caches (audit F-21).
loadHistoryCacheReport :: FilePath -> IO (HistoryCache, Maybe Text)
loadHistoryCacheReport path = do
  exists <- doesFileExist path
  if not exists
    then pure (emptyHistoryCache, Nothing)
    else do
      res <- trySync (BS.readFile path)
      case res of
        Left ex ->
          pure (emptyHistoryCache, Just ("failed to read history cache " <> T.pack path <> ": " <> renderException ex <> "; starting fresh"))
        Right content -> case eitherDecodeStrict content of
          Left err ->
            pure (emptyHistoryCache, Just ("corrupt history cache " <> T.pack path <> " (" <> T.pack err <> "); starting fresh"))
          Right cache ->
            pure (cache, Nothing)

-- | Loads the history cache from disk, reporting corruption warnings to @stderr@.
loadHistoryCache :: FilePath -> IO HistoryCache
loadHistoryCache path = do
  (cache, mWarn) <- loadHistoryCacheReport path
  case mWarn of
    Just w  -> hPutStrLn stderr ("buildr: " <> T.unpack w)
    Nothing -> pure ()
  pure cache

-- | Persists the history cache atomically under a cross-process lock (audit F-21).
saveHistoryCache :: FilePath -> HistoryCache -> IO (Either Text ())
saveHistoryCache path cache = do
  res <- trySync $ withFileLockTimeout defaultLockBudgetUs path (writeFileAtomic path (encode cache))
  case res of
    Left ex                -> pure (Left (renderException ex))
    Right (LockTimeout lp) -> pure (Left ("timed out waiting for lock: " <> T.pack lp))
    Right (Acquired ())    -> pure (Right ())

-- | Atomically reads the latest history cache from disk, applies @transform@,
-- and writes the result back under a cross-process lock so concurrent builds
-- never clobber each other's timings (audit F-21).
updateHistoryCache :: FilePath -> (HistoryCache -> HistoryCache) -> IO (Either Text ())
updateHistoryCache path transform = do
  res <- trySync $ withFileLockTimeout defaultLockBudgetUs path $ do
    existing <- loadHistoryCache path
    writeFileAtomic path (encode (transform existing))
  case res of
    Left ex                -> pure (Left (renderException ex))
    Right (LockTimeout lp) -> pure (Left ("timed out waiting for lock: " <> T.pack lp))
    Right (Acquired ())    -> pure (Right ())
