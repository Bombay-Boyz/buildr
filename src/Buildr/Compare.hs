{-# LANGUAGE DeriveGeneric #-}
-- |
-- Module      : Buildr.Compare
-- Description : Current build vs the previous comparable build of the same project.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Report §6.3 C / §12.3 "previous-build comparison". After each finished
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
    -- * Persistence (one file, one entry per project)
  , defaultSummaryPath
  , loadPreviousSummary
  , savePreviousSummary
  ) where

import Buildr.Event
  ( BuildOutcome (..)
  , DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , ModuleName (..)
  , SourceSpan (..)
  , UnitId (..)
  )
import Buildr.Exception (renderException, trySync)
import Buildr.Utf8 (LockResult (..), defaultLockBudgetUs, withFileLockTimeout, writeFileAtomic)
import Buildr.Model
import Data.Aeson (FromJSON, ToJSON, eitherDecodeStrict, encode)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)
import System.Directory (XdgDirectory (..), doesFileExist, getXdgDirectory)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | Bumped whenever the stored shape changes; older files are ignored (v2 adds 'bsJobs').
summaryFormatVersion :: Int
summaryFormatVersion = 2

data BuildSummary = BuildSummary
  { bsFormat       :: !Int
  , bsProject      :: !FilePath
  , bsGhcVersion   :: !Text
  , bsCabalVersion :: !Text
  , bsOptLevel     :: !Text
  , bsJobs         :: !(Maybe Int)           -- ^ effective -j slot count, Nothing if implicit/unknown
  , bsOutcome      :: !Text                  -- ^ success | failed | cancelled
  , bsWallMs       :: !Int64
  , bsCompiled     :: !(Map Text Int64)      -- ^ "unit/Module" -> ms, modules GHC compiled
  , bsUpToDate     :: !Int                   -- ^ known modules GHC did not need to compile
  , bsWarnings     :: !(Set Text)            -- ^ fingerprints
  , bsErrors       :: !(Set Text)
  } deriving (Eq, Show, Generic)

instance ToJSON BuildSummary
instance FromJSON BuildSummary

-- | Stable identity of a diagnostic across builds: file, GHC code and first
-- message line. The line number is deliberately left out, because unrelated
-- edits move it.
warningFingerprint :: DiagnosticPayload -> Text
warningFingerprint d =
  T.intercalate "|"
    [ T.pack (spanFile (diagSpan d))
    , maybe "-" (T.pack . show) (diagCode d)
    , case diagMessage d of
        (l : _) -> T.strip l
        []      -> ""
    ]

-- | Builds a summary purely from the final model, measured wall time, and
-- effective job slot count ('Nothing' when implicit/unknown).
summarizeBuild :: FilePath -> Text -> Text -> Text -> Maybe Int -> Int64 -> BuildModel -> BuildSummary
summarizeBuild project ghcV cabalV opt jobs wallNs m =
  let mods = [ (u, mi) | u <- Map.elems (bmUnits m), mi <- Map.elems (uiModules u) ]
      key u mi = unUnitId (uiId u) <> "/" <> unModuleName (miName mi)
      compiled = Map.fromList [ (key u mi, ms) | (u, mi) <- mods, ModDone ms _ <- [miStatus mi] ]
      upToDate = length [ () | (_, mi) <- mods, miStatus mi == ModPending ]
      diags sev = Set.fromList [ warningFingerprint d | d <- bmDiagnostics m, diagSeverity d == sev ]
      outcome = case bmOutcome m of
        Just BuildSuccess   -> "success"
        Just BuildFailed    -> "failed"
        Just BuildCancelled -> "cancelled"
        Nothing             -> "unfinished"
  in BuildSummary summaryFormatVersion project ghcV cabalV opt jobs outcome
       (wallNs `div` 1000000) compiled upToDate (diags SeverityWarning) (diags SeverityError)

data ModuleDelta = ModuleDelta
  { mdModule :: !Text
  , mdPrevMs :: !Int64
  , mdCurMs  :: !Int64
  } deriving (Eq, Show)

data Comparison
  = Incomparable ![Text]          -- ^ reasons, e.g. "GHC 9.10.1 -> 9.12.2"
  | Comparable !ComparisonDetail
  deriving (Eq, Show)

data ComparisonDetail = ComparisonDetail
      { cmpPrevOutcome   :: !Text
      , cmpWallPrevMs    :: !Int64
      , cmpWallCurMs     :: !Int64
      , cmpCompiled      :: ![Text]        -- ^ modules compiled this build
      , cmpUpToDate      :: !Int
      , cmpNewWarnings   :: ![Text]
      , cmpResolved      :: ![Text]
      , cmpUnchangedWarn :: !Int
      , cmpNewErrors     :: ![Text]
      , cmpBiggestDeltas :: ![ModuleDelta]  -- ^ modules compiled in both, largest |change| first
      }
  deriving (Eq, Show)

-- | @compareBuilds previous current@.
compareBuilds :: BuildSummary -> BuildSummary -> Comparison
compareBuilds prev cur
  | not (null reasons) = Incomparable reasons
  | otherwise =
      Comparable ComparisonDetail
        { cmpPrevOutcome   = bsOutcome prev
        , cmpWallPrevMs    = bsWallMs prev
        , cmpWallCurMs     = bsWallMs cur
        , cmpCompiled      = Map.keys (bsCompiled cur)
        , cmpUpToDate      = bsUpToDate cur
        , cmpNewWarnings   = Set.toList (bsWarnings cur `Set.difference` bsWarnings prev)
        , cmpResolved      = Set.toList (bsWarnings prev `Set.difference` bsWarnings cur)
        , cmpUnchangedWarn = Set.size (bsWarnings cur `Set.intersection` bsWarnings prev)
        , cmpNewErrors     = Set.toList (bsErrors cur `Set.difference` bsErrors prev)
        , cmpBiggestDeltas = take 3 (sortOn (\d -> Down (abs (mdCurMs d - mdPrevMs d))) deltas)
        }
  where
    reasons = concat
      [ [ "project " <> T.pack (bsProject prev) <> " -> " <> T.pack (bsProject cur) | bsProject prev /= bsProject cur ]
      , [ "GHC " <> bsGhcVersion prev <> " -> " <> bsGhcVersion cur | bsGhcVersion prev /= bsGhcVersion cur ]
      , [ "cabal " <> bsCabalVersion prev <> " -> " <> bsCabalVersion cur | bsCabalVersion prev /= bsCabalVersion cur ]
      , [ "optimisation " <> bsOptLevel prev <> " -> " <> bsOptLevel cur | bsOptLevel prev /= bsOptLevel cur ]
      , [ "jobs " <> fmtJobs (bsJobs prev) <> " -> " <> fmtJobs (bsJobs cur) | bsJobs prev /= bsJobs cur ]
      , [ "stored summary format " <> T.pack (show (bsFormat prev)) | bsFormat prev /= summaryFormatVersion ]
      ]
    fmtJobs = maybe "unknown" (T.pack . show)
    deltas =
      [ ModuleDelta k p c
      | (k, c) <- Map.toList (bsCompiled cur)
      , Just p <- [Map.lookup k (bsCompiled prev)]
      , p /= c ]

-- | Compact text block; every number is labelled with what it compares.
renderComparison :: Comparison -> Text
renderComparison (Incomparable rs) =
  "vs previous build: not comparable (" <> T.intercalate "; " rs <> ")\n"
renderComparison (Comparable c) =
  T.unlines $
    [ "vs previous build (" <> cmpPrevOutcome c <> "): wall " <> ms (cmpWallPrevMs c) <> " -> " <> ms (cmpWallCurMs c)
        <> " (" <> signed (cmpWallCurMs c - cmpWallPrevMs c) <> ")"
    , "  compiled " <> n (length (cmpCompiled c)) <> " module(s), " <> n (cmpUpToDate c) <> " up to date"
        <> listTail (map shortName (cmpCompiled c))
    , "  warnings: " <> n (length (cmpNewWarnings c)) <> " new, " <> n (length (cmpResolved c)) <> " resolved, "
        <> n (cmpUnchangedWarn c) <> " unchanged"
    ]
    <> [ "    + " <> w | w <- take 5 (cmpNewWarnings c) ]
    <> [ "    - " <> w | w <- take 5 (cmpResolved c) ]
    <> [ "  new errors: " <> n (length (cmpNewErrors c)) | not (null (cmpNewErrors c)) ]
    <> [ "  " <> mdModule d <> ": " <> ms (mdPrevMs d) <> " -> " <> ms (mdCurMs d) | d <- cmpBiggestDeltas c ]
  where
    n = T.pack . show
    ms x = T.pack (show x) <> "ms"
    signed x = (if x >= 0 then "+" else "") <> ms x
    shortName k = case T.breakOnEnd "/" k of
      (_, m) | not (T.null m) -> m
      _                       -> k
    listTail [] = ""
    listTail xs = ": " <> T.intercalate ", " (take 6 xs) <> (if length xs > 6 then ", ..." else "")

-- | @$XDG_CACHE_HOME/buildr/builds.json@, next to the timing history.
defaultSummaryPath :: IO FilePath
defaultSummaryPath = do
  dir <- getXdgDirectory XdgCache "buildr"
  pure (dir </> "builds.json")

loadAll :: FilePath -> IO (Map FilePath BuildSummary)
loadAll path = do
  exists <- doesFileExist path
  if not exists then pure Map.empty else do
    r <- trySync (BS.readFile path)
    case r of
      Left ex -> do
        hPutStrLn stderr ("buildr: failed to read build summaries " <> path <> ": " <> T.unpack (renderException ex) <> "; starting fresh")
        pure Map.empty
      Right bytes -> case eitherDecodeStrict bytes of
        Right m -> do
          let current = Map.filter (\s -> bsFormat s == summaryFormatVersion) m
              dropped = Map.size m - Map.size current
          if dropped > 0
            then hPutStrLn stderr ("buildr: ignoring " <> show dropped <> " legacy build summary entry(ies); expected format v" <> show summaryFormatVersion)
            else pure ()
          pure current
        Left err -> do
          hPutStrLn stderr ("buildr: corrupt build summaries " <> path <> " (" <> err <> "); starting fresh")
          pure Map.empty

-- | The stored summary for this project, if any.
loadPreviousSummary :: FilePath -> FilePath -> IO (Maybe BuildSummary)
loadPreviousSummary path project = Map.lookup project <$> loadAll path

-- | Replaces this project's entry atomically under a cross-process lock so
-- concurrent builds never lose each other's summaries (audit F-21).
savePreviousSummary :: FilePath -> BuildSummary -> IO ()
savePreviousSummary path s = do
  r <- trySync $ withFileLockTimeout defaultLockBudgetUs path $ do
    allS <- loadAll path
    writeFileAtomic path (encode (Map.insert (bsProject s) s allS))
  case r of
    Left ex ->
      hPutStrLn stderr ("buildr: failed to save build summary " <> path <> ": " <> T.unpack (renderException ex))
    Right (LockTimeout lp) ->
      hPutStrLn stderr ("buildr: timed out waiting for lock: " <> lp)
    Right (Acquired ()) -> pure ()
