-- |
-- Module      : Buildr.Cli.Build.Plan
-- Description : Plan freshness, PlanGate synchronization, wrapper shims, and local unit graph discovery.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Cli.Build.Plan
  ( ensureShim
  , planIsFresh
  , planModTime
  , PlanGate
  , newPlanGate
  , planGateClosed
  , gatedEvent
  , openPlanGate
  , deferredPlanLoaderFrom
  , discoverLocalUnitGraphsFrom
  , discoverUnitGraphWithGhc
  ) where

import Buildr.Event
  ( Event
  , EventPayload (PayloadGraphKnown)
  , EventSource (SrcGraph)
  , GraphEdge
  , ModuleNode
  , PlanUnit (puComponent, puId, puStyle)
  , UnitId (unUnitId)
  , UnitStyle (StyleLocal)
  , ValueKind (ValueReported)
  , mkEvent
  )
import Buildr.Exception (tryIO)
import Buildr.Graph (discoverSourceFiles, discoverUnitGraph, parseGhcMakefileDeps)
import Buildr.Plan (loadLocalPackageDirs, loadPlanJson, parseHsSourceDirs)
import Buildr.Platform.Shim (ensureShim)
import Buildr.Utf8 (readUtf8File)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (bracket, uninterruptibleMask_)
import Control.Monad (filterM, foldM)
import Data.Either (fromRight)
import Data.Map.Strict qualified as Map (elems, findWithDefault)
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set (empty, insert, member)
import Data.Text qualified as T (drop, isPrefixOf, unpack)
import Data.Time (UTCTime)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getModificationTime
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  )
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (makeRelative, takeExtension, takeFileName, (</>))
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)

-- | True when plan.json exists and is newer than every project/package file
-- that can change the plan (.cabal files, cabal.project, cabal.project.local,
-- cabal.project.freeze) across the workspace and every package directory listed
-- in plan.json, guarding against symlink cycles.
planIsFresh :: FilePath -> IO Bool
planIsFresh planPath = do
  exists <- doesFileExist planPath
  if not exists
    then pure False
    else do
      ePlanT <- tryIO (getModificationTime planPath)
      case ePlanT of
        Left _ -> pure False
        Right planT -> do
          pkgDirs <- Map.elems <$> loadLocalPackageDirs planPath
          files <- collectPlanFiles ("." : pkgDirs)
          eTimes <- mapM (tryIO . getModificationTime) files
          pure (all (\case Right t -> t < planT; Left _ -> False) eTimes)
 where
  ignoredDirs = [".git", "dist-newstyle", ".stack-work", "_build", ".bgo", "tmp"]
  relevant f =
    takeExtension f == ".cabal"
      || takeFileName f `elem` ["cabal.project", "cabal.project.local", "cabal.project.freeze"]
  collectPlanFiles roots = go Set.empty roots []
  go _ [] acc = pure acc
  go visited (d : ds) acc = do
    eCanon <- tryIO (canonicalizePath d)
    case eCanon of
      Left _ -> go visited ds acc
      Right cd
        | Set.member cd visited -> go visited ds acc
        | otherwise -> do
            eEntries <- tryIO (listDirectory d)
            case eEntries of
              Left _ -> go (Set.insert cd visited) ds acc
              Right entries -> do
                (subDirs, relFiles) <-
                  foldM
                    ( \(sds, rfs) e -> do
                        let fp = d </> e
                        isDir <- doesDirectoryExist fp
                        if isDir
                          then pure (if e `elem` ignoredDirs then sds else fp : sds, rfs)
                          else pure (sds, if relevant fp then fp : rfs else rfs)
                    )
                    ([], [])
                    entries
                go (Set.insert cd visited) (subDirs <> ds) (relFiles <> acc)

-- | Explicit three-state gate preventing duplicate plan/graph emission if
-- 'deferredPlanLoader' is cancelled mid-open (R-M01).
data GateState
  = GateClosed ![Event] !Int
  | GateOpening
  | GateOpen

maxGatedEvents :: Int
maxGatedEvents = 10_000

-- | Holds events until the build plan is known, so no event is ever matched
-- against units that do not exist yet.
newtype PlanGate = PlanGate (MVar GateState)

newPlanGate :: Bool -> IO PlanGate
newPlanGate open = PlanGate <$> newMVar (if open then GateOpen else GateClosed [] 0)

planGateClosed :: PlanGate -> IO Bool
planGateClosed (PlanGate v) = do
  st <- readMVar v
  pure $ case st of
    GateClosed _ _ -> True
    GateOpening -> False
    GateOpen -> False

-- | Delivers an event now if the gate is open, otherwise holds it up to
-- 'maxGatedEvents'. If the cap is reached (for example, a producer that never
-- writes @plan.json@ flooding events), flushes the buffered events in arrival
-- order and opens the gate so memory stays bounded without silently dropping
-- events or burning O(n^2) time in @take@.
gatedEvent :: PlanGate -> (Event -> IO ()) -> Event -> IO ()
gatedEvent (PlanGate v) handler ev = modifyMVar_ v $ \case
  GateOpen -> handler ev >> pure GateOpen
  GateOpening -> handler ev >> pure GateOpening
  GateClosed q n
    | n + 1 >= maxGatedEvents -> uninterruptibleMask_ (mapM_ handler (reverse (ev : q)) >> pure GateOpen)
    | otherwise -> pure (GateClosed (ev : q) (n + 1))

-- | Transitions @GateClosed -> GateOpening -> GateOpen@ under
-- 'uninterruptibleMask_' so async cancellation cannot leave the gate closed
-- after 'applyPlan' has already fired (R-M01). Idempotent.
openPlanGate :: PlanGate -> (Event -> IO ()) -> IO () -> IO ()
openPlanGate (PlanGate v) handler applyPlan = uninterruptibleMask_ $ do
  mQueue <- modifyMVar v $ \case
    GateClosed q _ -> pure (GateOpening, Just (reverse q))
    GateOpening -> pure (GateOpening, Nothing)
    GateOpen -> pure (GateOpen, Nothing)
  case mQueue of
    Nothing -> pure ()
    Just q -> do
      applyPlan
      mapM_ handler q
      modifyMVar_ v (const (pure GateOpen))

-- | Waits for the running @cabal build@ to write a new plan.json at @planPath@ (R-M02).
deferredPlanLoaderFrom :: FilePath -> Maybe UTCTime -> ([PlanUnit] -> IO ()) -> IO ()
deferredPlanLoaderFrom planPath before open = go (0 :: Int)
 where
  go n = do
    t <- planModTime planPath
    let newer = case (t, before) of
          (Just a, Just b) -> a > b
          (Just _, Nothing) -> True
          _ -> False
    if newer || (n >= 50 && isJust t)
      then do
        r <- loadPlanJson planPath
        case r of
          Right us -> open us
          Left _ -> threadDelay 30000 >> go (n + 1) -- still being written
      else threadDelay 30000 >> go (n + 1)

planModTime :: FilePath -> IO (Maybe UTCTime)
planModTime p = do
  e <- doesFileExist p
  if e then either (const Nothing) Just <$> tryIO (getModificationTime p) else pure Nothing

-- | Runs @ghc -M@ on a single source directory with a 10s timeout and parses
-- the resulting Makefile dependencies via 'parseGhcMakefileDeps' (IMP-D09).
-- Returns 'Nothing' when GHC is unavailable, fails, times out, or yields no
-- modules so callers can fall back cleanly to the source-scan preview.
discoverUnitGraphWithGhc :: FilePath -> FilePath -> IO (Maybe ([ModuleNode], [GraphEdge]))
discoverUnitGraphWithGhc ghcBin srcDir = do
  files <- discoverSourceFiles srcDir
  if null files
    then pure Nothing
    else do
      tmpBase <- getTemporaryDirectory
      nowNs <- getMonotonicTimeNSec
      let tmpDir = tmpBase </> ("buildr-dep-" <> show nowNs)
          mkPath = tmpDir </> "Makefile.dep"
      eRes <-
        tryIO
          $ bracket
            (createDirectoryIfMissing True tmpDir >> pure tmpDir)
            removeDirectoryRecursive
          $ \_ -> do
            let args = ["-M", "-dep-makefile", mkPath, "-dep-suffix", "", "-i" <> srcDir] <> files
            mProc <- timeout 10_000_000 (readProcessWithExitCode ghcBin args "")
            case mProc of
              Just (ExitSuccess, _, _) -> do
                exists <- doesFileExist mkPath
                if not exists
                  then pure Nothing
                  else do
                    txt <- readUtf8File mkPath
                    cwd <- canonicalizePath "."
                    absSrc <- canonicalizePath srcDir
                    let rel = makeRelative cwd absSrc
                        -- Only substitute the cwd-relative root when srcDir sits inside cwd;
                        -- otherwise preserve srcDir verbatim (avoids /var -> /private/var mismatch on macOS).
                        effRoot = if rel /= absSrc then rel else srcDir
                        (ns, es) = parseGhcMakefileDeps effRoot txt
                    pure (if null ns then Nothing else Just (ns, es))
              _ -> pure Nothing
      pure (fromRight Nothing eRes)

-- | Upfront discovery of module dependency graphs for local Cabal units from @planPath@ (R-M02, R-L03).
discoverLocalUnitGraphsFrom :: FilePath -> [PlanUnit] -> IO [Event]
discoverLocalUnitGraphsFrom planPath units = do
  let localUnits = filter (\u -> puStyle u == StyleLocal) units
  pkgDirs <- loadLocalPackageDirs planPath
  fmap concat (mapM (discoverForUnit pkgDirs) localUnits)
 where
  -- Where the component's sources are: the package directory from
  -- plan.json (multi-package projects keep packages in subdirectories),
  -- joined with the component's hs-source-dirs from its .cabal file. If
  -- that cannot be read, fall back to conventional directory names.
  discoverForUnit pkgDirs u = do
    let pkgDir = Map.findWithDefault "." (unUnitId (puId u)) pkgDirs
    let orElse act def = fromRight def <$> tryIO act
    cabalFiles <-
      (filter ((== ".cabal") . takeExtension) <$> listDirectory pkgDir)
        `orElse` []
    fromCabal <- case cabalFiles of
      [cf] -> do
        txt <- readUtf8File (pkgDir </> cf) `orElse` ""
        pure (parseHsSourceDirs (puComponent u) txt)
      _ -> pure Nothing
    let guessed = case puComponent u of
          "lib" -> ["src", "lib", "."]
          comp
            | "exe:" `T.isPrefixOf` comp -> [T.unpack (T.drop 4 comp), "app", "exe", "src"]
            | "test:" `T.isPrefixOf` comp -> [T.unpack (T.drop 5 comp), "test", "tests"]
            | "bench:" `T.isPrefixOf` comp -> [T.unpack (T.drop 6 comp), "bench", "benchmarks"]
            | "flib:" `T.isPrefixOf` comp -> [T.unpack (T.drop 5 comp), "src", "flib"]
            | otherwise -> ["src"]
        candidates = map (pkgDir </>) (fromMaybe guessed fromCabal)
    dirsExist <- filterM doesDirectoryExist candidates
    let scanDirs = if isJust fromCabal then dirsExist else take 1 dirsExist
    graphs <-
      mapM
        ( \sd -> do
            mGhc <- discoverUnitGraphWithGhc "ghc" sd
            case mGhc of
              Just g -> pure g
              Nothing -> discoverUnitGraph sd
        )
        scanDirs
    let mods = concatMap fst graphs
        edges = concatMap snd graphs
    tNs <- getMonotonicTimeNSec
    if null mods
      then pure []
      else pure [mkEvent 2 (fromIntegral tNs) SrcGraph ValueReported (PayloadGraphKnown (puId u) mods edges)]
