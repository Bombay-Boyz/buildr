{-# LANGUAGE DeriveGeneric #-}

-- |
-- Module      : Buildr.Compare
-- Description : Current build vs the previous comparable build of the same project.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Previous-build comparison. After each finished
-- build, buildr stores a small versioned 'BuildSummary' per project, made
-- only from what the model observed. The next build is compared with it:
--
--   * which modules GHC compiled this time, and how many it did not need to;
--   * warnings that are new, resolved or unchanged, by fingerprint;
--   * wall-time change and the largest per-module duration changes.
--
-- Two builds are 'Incomparable' when the GHC version, cabal version or
-- optimisation level differ; buildr then says why instead of showing deltas.
-- Everything here is pure; persistence is two small IO functions at the end.
module Buildr.Compare
  ( BuildSummary (..)
  , Comparison (..)
  , ComparisonDetail (..)
  , ModuleDelta (..)
  , summaryFormatVersion
  , summarizeBuild
  , compareBuilds
  , renderComparison
  , warningFingerprint

    -- * Persistence (one file, one entry per project + 50-build history ring)
  , defaultSummaryPath
  , loadPreviousSummary
  , savePreviousSummary
  , maxBuildHistoryRecords
  , defaultBuildHistoryPath
  , loadBuildHistory
  , recordBuildHistory
  ) where

import Buildr.Error (describePersistError)
import Buildr.Event
  ( BuildOutcome (..)
  , DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , ModuleName (..)
  , SourceSpan (..)
  , UnitId (..)
  )
import Buildr.Exception (renderException, trySync)
import Buildr.Lock (defaultLockBudgetUs, withFileLockOrError)
import Buildr.Model
import Buildr.Utf8 (writeFileAtomic)
import Control.Monad (when)
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict, encode)
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)
import System.Directory (XdgDirectory (..), copyFile, doesFileExist, getXdgDirectory)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Bumped whenever the stored shape changes; older files are ignored (v2 adds 'bsJobs').
summaryFormatVersion :: Int
summaryFormatVersion = 2

data BuildSummary = BuildSummary
  { bsFormat :: !Int
  , bsProject :: !FilePath
  , bsGhcVersion :: !Text
  , bsCabalVersion :: !Text
  , bsOptLevel :: !Text
  , bsJobs :: !(Maybe Int)
  -- ^ effective -j slot count, Nothing if implicit/unknown
  , bsOutcome :: !Text
  -- ^ success | failed | cancelled
  , bsWallMs :: !Int64
  , bsCompiled :: !(Map Text Int64)
  -- ^ "unit/Module" -> ms, modules GHC compiled
  , bsUpToDate :: !Int
  -- ^ known modules GHC did not need to compile
  , bsWarnings :: !(Set Text)
  -- ^ fingerprints
  , bsErrors :: !(Set Text)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BuildSummary
instance FromJSON BuildSummary

-- | Stable identity of a diagnostic across builds: file, GHC code and first
-- message line. The line number is deliberately left out, because unrelated
-- edits move it.
warningFingerprint :: DiagnosticPayload -> Text
warningFingerprint d =
  T.intercalate
    "|"
    [ T.pack (spanFile (diagSpan d))
    , maybe "-" (T.pack . show) (diagCode d)
    , case diagMessage d of
        (l : _) -> T.strip l
        [] -> ""
    ]

-- | Builds a summary purely from the final model, measured wall time, and
-- effective job slot count ('Nothing' when implicit/unknown).
summarizeBuild :: FilePath -> Text -> Text -> Text -> Maybe Int -> Int64 -> BuildModel -> BuildSummary
summarizeBuild project ghcV cabalV opt jobs wallNs m =
  let mods = [(u, mi) | u <- Map.elems (bmUnits m), mi <- Map.elems (uiModules u)]
      key u mi = unUnitId (uiId u) <> "/" <> unModuleName (miName mi)
      compiled = Map.fromList [(key u mi, ms) | (u, mi) <- mods, ModDone ms _ <- [miStatus mi]]
      -- Only treat pending modules as up to date when the build succeeded (D6).
      upToDate =
        if bmOutcome m == Just BuildSuccess
          then length [() | (_, mi) <- mods, miStatus mi == ModPending]
          else 0
      diags sev = Set.fromList [warningFingerprint d | d <- bmDiagnostics m, diagSeverity d == sev]
      outcome = case bmOutcome m of
        Just BuildSuccess -> "success"
        Just BuildFailed -> "failed"
        Just BuildCancelled -> "cancelled"
        Nothing -> "unfinished"
   in BuildSummary
        summaryFormatVersion
        project
        ghcV
        cabalV
        opt
        jobs
        outcome
        (wallNs `div` 1000000)
        compiled
        upToDate
        (diags SeverityWarning)
        (diags SeverityError)

data ModuleDelta = ModuleDelta
  { mdModule :: !Text
  , mdPrevMs :: !Int64
  , mdCurMs :: !Int64
  }
  deriving stock (Eq, Show)

data Comparison
  = -- | reasons, e.g. "GHC 9.10.1 -> 9.12.2"
    Incomparable ![Text]
  | Comparable !ComparisonDetail
  deriving stock (Eq, Show)

data ComparisonDetail = ComparisonDetail
  { cmpPrevOutcome :: !Text
  , cmpWallPrevMs :: !Int64
  , cmpWallCurMs :: !Int64
  , cmpCompiled :: ![Text]
  -- ^ modules compiled this build
  , cmpUpToDate :: !Int
  , cmpNewWarnings :: ![Text]
  , cmpResolved :: ![Text]
  , cmpUnchangedWarn :: !Int
  , cmpNewErrors :: ![Text]
  , cmpBiggestDeltas :: ![ModuleDelta]
  -- ^ modules compiled in both, largest |change| first
  }
  deriving stock (Eq, Show)

-- | @compareBuilds previous current@.
compareBuilds :: BuildSummary -> BuildSummary -> Comparison
compareBuilds prev cur
  | not (null reasons) = Incomparable reasons
  | otherwise =
      Comparable
        ComparisonDetail
          { cmpPrevOutcome = bsOutcome prev
          , cmpWallPrevMs = bsWallMs prev
          , cmpWallCurMs = bsWallMs cur
          , cmpCompiled = Map.keys (bsCompiled cur)
          , cmpUpToDate = bsUpToDate cur
          , cmpNewWarnings = Set.toList (bsWarnings cur `Set.difference` bsWarnings prev)
          , cmpResolved = Set.toList (bsWarnings prev `Set.difference` bsWarnings cur)
          , cmpUnchangedWarn = Set.size (bsWarnings cur `Set.intersection` bsWarnings prev)
          , cmpNewErrors = Set.toList (bsErrors cur `Set.difference` bsErrors prev)
          , cmpBiggestDeltas = take 3 (sortOn (\d -> Down (abs (mdCurMs d - mdPrevMs d))) deltas)
          }
 where
  reasons =
    concat
      [ ["project " <> T.pack (bsProject prev) <> " -> " <> T.pack (bsProject cur) | bsProject prev /= bsProject cur]
      , ["GHC " <> bsGhcVersion prev <> " -> " <> bsGhcVersion cur | bsGhcVersion prev /= bsGhcVersion cur]
      , ["cabal " <> bsCabalVersion prev <> " -> " <> bsCabalVersion cur | bsCabalVersion prev /= bsCabalVersion cur]
      , ["optimisation " <> bsOptLevel prev <> " -> " <> bsOptLevel cur | bsOptLevel prev /= bsOptLevel cur]
      , ["jobs " <> fmtJobs (bsJobs prev) <> " -> " <> fmtJobs (bsJobs cur) | bsJobs prev /= bsJobs cur]
      , ["stored summary format " <> T.pack (show (bsFormat prev)) | bsFormat prev /= summaryFormatVersion]
      ]
  fmtJobs = maybe "unknown" (T.pack . show)
  deltas =
    [ ModuleDelta k p c
    | (k, c) <- Map.toList (bsCompiled cur)
    , Just p <- [Map.lookup k (bsCompiled prev)]
    , p /= c
    ]

-- | Compact text block; every number is labelled with what it compares.
renderComparison :: Comparison -> Text
renderComparison (Incomparable rs) =
  "vs previous build: not comparable (" <> T.intercalate "; " rs <> ")\n"
renderComparison (Comparable c) =
  T.unlines $
    [ "vs previous build ("
        <> cmpPrevOutcome c
        <> "): wall "
        <> ms (cmpWallPrevMs c)
        <> " -> "
        <> ms (cmpWallCurMs c)
        <> " ("
        <> signed (cmpWallCurMs c - cmpWallPrevMs c)
        <> ")"
    , "  compiled "
        <> n (length (cmpCompiled c))
        <> " module(s), "
        <> n (cmpUpToDate c)
        <> " up to date"
        <> listTail (map shortName (cmpCompiled c))
    , "  warnings: "
        <> n (length (cmpNewWarnings c))
        <> " new, "
        <> n (length (cmpResolved c))
        <> " resolved, "
        <> n (cmpUnchangedWarn c)
        <> " unchanged"
    ]
      <> ["    + " <> w | w <- take 5 (cmpNewWarnings c)]
      <> ["    - " <> w | w <- take 5 (cmpResolved c)]
      <> ["  new errors: " <> n (length (cmpNewErrors c)) | not (null (cmpNewErrors c))]
      <> ["  " <> mdModule d <> ": " <> ms (mdPrevMs d) <> " -> " <> ms (mdCurMs d) | d <- cmpBiggestDeltas c]
 where
  n = T.pack . show
  ms x = T.pack (show x) <> "ms"
  signed x = (if x >= 0 then "+" else "") <> ms x
  shortName k = case T.breakOnEnd "/" k of
    (_, m) | not (T.null m) -> m
    _ -> k
  listTail [] = ""
  listTail xs = ": " <> T.intercalate ", " (take 6 xs) <> (if length xs > 6 then ", ..." else "")

-- | @$XDG_CACHE_HOME/buildr/builds.json@, next to the timing history.
defaultSummaryPath :: IO FilePath
defaultSummaryPath = do
  dir <- getXdgDirectory XdgCache "buildr"
  pure (dir </> "builds.json")

data SummaryLoad a
  = SummaryMissing
  | SummaryOk !a
  | SummaryCorrupt !Text
  | SummaryReadError !Text

loadAllStatus :: FilePath -> IO (SummaryLoad (Map FilePath BuildSummary))
loadAllStatus path = do
  exists <- doesFileExist path
  if not exists
    then pure SummaryMissing
    else do
      r <- trySync (BS.readFile path)
      case r of
        Left ex -> pure (SummaryReadError (renderException ex))
        Right bytes -> case eitherDecodeStrict bytes of
          Right m -> do
            let current = Map.filter (\s -> bsFormat s == summaryFormatVersion) m
                dropped = Map.size m - Map.size current
            when (dropped > 0) $
              hPutStrLn stderr ("buildr: ignoring " <> show dropped <> " legacy build summary entry(ies); expected format v" <> show summaryFormatVersion)
            pure (SummaryOk current)
          Left err -> pure (SummaryCorrupt (T.pack err))

loadAll :: FilePath -> IO (Map FilePath BuildSummary)
loadAll path = do
  st <- loadAllStatus path
  case st of
    SummaryMissing -> pure Map.empty
    SummaryOk m -> pure m
    SummaryReadError msg -> do
      hPutStrLn stderr ("buildr: failed to read build summaries " <> path <> ": " <> T.unpack msg)
      pure Map.empty
    SummaryCorrupt err -> do
      hPutStrLn stderr ("buildr: corrupt build summaries " <> path <> " (" <> T.unpack err <> ")")
      pure Map.empty

-- | The stored summary for this project, if any.
loadPreviousSummary :: FilePath -> FilePath -> IO (Maybe BuildSummary)
loadPreviousSummary path project = Map.lookup project <$> loadAll path

-- | Replaces this project's entry atomically under a cross-process lock so
-- concurrent builds never lose each other's summaries. Refuses to overwrite on
-- read errors and backs up corrupt files to @.corrupt@ first (R-M13).
savePreviousSummary :: FilePath -> BuildSummary -> IO ()
savePreviousSummary path s = do
  r <- withFileLockOrError defaultLockBudgetUs path $ do
    st <- loadAllStatus path
    case st of
      SummaryReadError msg ->
        hPutStrLn stderr ("buildr: refusing to overwrite unreadable build summaries " <> path <> ": " <> T.unpack msg)
      SummaryCorrupt err -> do
        let backup = path <> ".corrupt"
        _ <- trySync (copyFile path backup)
        hPutStrLn stderr ("buildr: backed up corrupt build summaries (" <> T.unpack err <> ") to " <> backup)
        writeFileAtomic path (encode (Map.singleton (bsProject s) s))
      SummaryMissing ->
        writeFileAtomic path (encode (Map.singleton (bsProject s) s))
      SummaryOk allS ->
        writeFileAtomic path (encode (Map.insert (bsProject s) s allS))
  case r of
    Left err ->
      hPutStrLn stderr ("buildr: " <> T.unpack (describePersistError err))
    Right () -> pure ()

-- | Maximum number of build summaries retained per comparable project config (R2).
maxBuildHistoryRecords :: Int
maxBuildHistoryRecords = 50

-- | @$XDG_CACHE_HOME/buildr/build-history.json@, holding up to 50 recent builds per project.
defaultBuildHistoryPath :: IO FilePath
defaultBuildHistoryPath = do
  dir <- getXdgDirectory XdgCache "buildr"
  pure (dir </> "build-history.json")

loadAllHistoryStatus :: FilePath -> IO (SummaryLoad (Map FilePath [BuildSummary]))
loadAllHistoryStatus path = do
  exists <- doesFileExist path
  if not exists
    then pure SummaryMissing
    else do
      r <- trySync (BS.readFile path)
      case r of
        Left ex -> pure (SummaryReadError (renderException ex))
        Right bytes -> case eitherDecodeStrict bytes of
          Right m -> pure (SummaryOk m)
          Left err -> pure (SummaryCorrupt (T.pack err))

-- | Loads recorded build history (oldest first) for a specific project.
loadBuildHistory :: FilePath -> FilePath -> IO [BuildSummary]
loadBuildHistory path project = do
  st <- loadAllHistoryStatus path
  case st of
    SummaryOk m -> pure (Map.findWithDefault [] project m)
    SummaryMissing -> pure []
    SummaryReadError msg -> do
      hPutStrLn stderr ("buildr: failed to read build history " <> path <> ": " <> T.unpack msg)
      pure []
    SummaryCorrupt err -> do
      hPutStrLn stderr ("buildr: corrupt build history " <> path <> " (" <> T.unpack err <> ")")
      pure []

-- | Appends a build summary to the project's rolling 50-build history ring (R2).
recordBuildHistory :: FilePath -> BuildSummary -> IO ()
recordBuildHistory path s = do
  r <- withFileLockOrError defaultLockBudgetUs path $ do
    let appendRing existing =
          let prev = Map.findWithDefault [] (bsProject s) existing
              kept = reverse (take maxBuildHistoryRecords (reverse (prev <> [s])))
           in Map.insert (bsProject s) kept existing
    st <- loadAllHistoryStatus path
    case st of
      SummaryReadError msg ->
        hPutStrLn stderr ("buildr: refusing to overwrite unreadable build history " <> path <> ": " <> T.unpack msg)
      SummaryCorrupt err -> do
        let backup = path <> ".corrupt"
        _ <- trySync (copyFile path backup)
        hPutStrLn stderr ("buildr: backed up corrupt build history (" <> T.unpack err <> ") to " <> backup)
        writeFileAtomic path (encode (appendRing Map.empty))
      SummaryMissing ->
        writeFileAtomic path (encode (appendRing Map.empty))
      SummaryOk allH ->
        writeFileAtomic path (encode (appendRing allH))
  case r of
    Left err ->
      hPutStrLn stderr ("buildr: " <> T.unpack (describePersistError err))
    Right () -> pure ()
