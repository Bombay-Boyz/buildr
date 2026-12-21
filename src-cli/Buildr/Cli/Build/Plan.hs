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
  , deferredPlanLoader
  , discoverLocalUnitGraphs
  ) where

import Buildr.Event
  ( Event
  , EventPayload (PayloadGraphKnown)
  , EventSource (SrcGraph)
  , PlanUnit (puComponent, puId, puStyle)
  , UnitId (unUnitId)
  , UnitStyle (StyleLocal)
  , ValueKind (ValueReported)
  , mkEvent
  )
import Buildr.Exception (tryIO, trySync)
import Buildr.Graph (discoverUnitGraph)
import Buildr.Plan (defaultPlanPath, loadLocalPackageDirs, loadPlanJson, parseHsSourceDirs)
import Buildr.Utf8 (readUtf8File)
import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, readMVar)
import Control.Monad (filterM, foldM)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Map.Strict as Map (elems, findWithDefault)
import qualified Data.Set as Set (empty, insert, member)
import qualified Data.Text as T (drop, isPrefixOf, unpack)
import Data.Time (UTCTime)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , getModificationTime
  , listDirectory
  , renamePath
  )
#if defined(mingw32_HOST_OS)
import Buildr.Exception (ignoreSync)
import Control.Exception (onException)
import Control.Monad (unless)
import System.Directory (copyFile, getFileSize, removeFile)
#else
import System.Directory (createFileLink, getSymbolicLinkTarget)
#endif
import System.FilePath ((</>), takeExtension, takeFileName)

-- | Places a shim executable for @target@ at @dst@.
-- On POSIX, atomically creates or updates a symlink.
-- On Windows, atomically copies the executable (avoiding Developer Mode /
-- admin privileges required for file symlinks) and skips copying when size
-- and mtime are already up to date.
ensureShim :: FilePath -> FilePath -> IO ()
ensureShim target dst = do
#if defined(mingw32_HOST_OS)
  upToDate <- do
    dstExists <- doesFileExist dst
    if not dstExists
      then pure False
      else do
        eCheck <- trySync $ do
          szSrc <- getFileSize target
          szDst <- getFileSize dst
          mtSrc <- getModificationTime target
          mtDst <- getModificationTime dst
          pure (szSrc == szDst && mtDst >= mtSrc)
        case eCheck of
          Right ok -> pure ok
          Left _   -> pure False
  unless upToDate $ do
    n <- getMonotonicTimeNSec
    let tmp = dst <> ".tmp" <> show n
    copyFile target tmp `onException` ignoreSync (removeFile tmp)
    renamePath tmp dst `onException` ignoreSync (removeFile tmp)
#else
  current <- trySync (getSymbolicLinkTarget dst)
  case current of
    Right t | t == target -> pure ()
    _ -> do
      n <- getMonotonicTimeNSec
      let tmp = dst <> ".tmp" <> show n
      createFileLink target tmp
      renamePath tmp dst
#endif

-- | True when plan.json exists and is newer than every project/package file
-- that can change the plan (.cabal files, cabal.project, cabal.project.local,
-- cabal.project.freeze) across the workspace and every package directory listed
-- in plan.json, guarding against symlink cycles (audit F-10).
planIsFresh :: FilePath -> IO Bool
planIsFresh planPath = do
  exists <- doesFileExist planPath
  if not exists then pure False else do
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
    relevant f = takeExtension f == ".cabal"
              || takeFileName f `elem` ["cabal.project", "cabal.project.local", "cabal.project.freeze"]
    collectPlanFiles roots = go Set.empty roots []
    go _ [] acc = pure acc
    go visited (d:ds) acc = do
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
                  (subDirs, relFiles) <- foldM (\(sds, rfs) e -> do
                    let fp = d </> e
                    isDir <- doesDirectoryExist fp
                    if isDir
                      then pure (if e `elem` ignoredDirs then sds else fp : sds, rfs)
                      else pure (sds, if relevant fp then fp : rfs else rfs)
                    ) ([], []) entries
                  go (Set.insert cd visited) (subDirs <> ds) (relFiles <> acc)

-- | Holds events until the build plan is known, so no event is ever matched
-- against units that do not exist yet. @Nothing@ = open; @Just q@ = closed
-- with held events (newest first).
newtype PlanGate = PlanGate (MVar (Maybe [Event]))

newPlanGate :: Bool -> IO PlanGate
newPlanGate open = PlanGate <$> newMVar (if open then Nothing else Just [])

planGateClosed :: PlanGate -> IO Bool
planGateClosed (PlanGate v) = isJust <$> readMVar v

-- | Delivers an event now if the gate is open, otherwise holds it.
gatedEvent :: PlanGate -> (Event -> IO ()) -> Event -> IO ()
gatedEvent (PlanGate v) handler ev = modifyMVar_ v $ \case
  Nothing -> handler ev >> pure Nothing
  Just q  -> pure (Just (ev : q))

-- | Runs @applyPlan@, then delivers every held event in arrival order, then
-- opens the gate. Idempotent: a second call does nothing.
openPlanGate :: PlanGate -> (Event -> IO ()) -> IO () -> IO ()
openPlanGate (PlanGate v) handler applyPlan = modifyMVar_ v $ \case
  Nothing -> pure Nothing
  Just q  -> applyPlan >> mapM_ handler (reverse q) >> pure Nothing

-- | Waits for the running @cabal build@ to write a new plan.json (newer than
-- @before@) that parses, then opens the gate with it. If no new plan appears
-- within 1.5 s the existing one is used: cabal does not rewrite an unchanged
-- plan. Cancelled by the caller when cabal exits.
deferredPlanLoader :: Maybe UTCTime -> ([PlanUnit] -> IO ()) -> IO ()
deferredPlanLoader before open = go (0 :: Int)
  where
    go n = do
      t <- planModTime defaultPlanPath
      let newer = case (t, before) of
            (Just a, Just b) -> a > b
            (Just _, Nothing) -> True
            _ -> False
      if newer || (n >= 50 && isJust t)
        then do
          r <- loadPlanJson defaultPlanPath
          case r of
            Right us -> open us
            Left _   -> threadDelay 30000 >> go (n + 1)   -- still being written
        else threadDelay 30000 >> go (n + 1)

planModTime :: FilePath -> IO (Maybe UTCTime)
planModTime p = do
  e <- doesFileExist p
  if e then either (const Nothing) Just <$> tryIO (getModificationTime p) else pure Nothing

-- | Upfront discovery of module dependency graphs for local Cabal units (§8.2, §10, §14).
discoverLocalUnitGraphs :: [PlanUnit] -> IO [Event]
discoverLocalUnitGraphs units = do
  let localUnits = filter (\u -> puStyle u == StyleLocal) units
  pkgDirs <- loadLocalPackageDirs defaultPlanPath
  fmap concat (mapM (discoverForUnit pkgDirs) localUnits)
  where
    -- Where the component's sources are: the package directory from
    -- plan.json (multi-package projects keep packages in subdirectories),
    -- joined with the component's hs-source-dirs from its .cabal file. If
    -- that cannot be read, fall back to conventional directory names.
    discoverForUnit pkgDirs u = do
      let pkgDir = Map.findWithDefault "." (unUnitId (puId u)) pkgDirs
      let orElse act def = either (const def) id <$> tryIO act
      cabalFiles <- (filter ((== ".cabal") . takeExtension) <$> listDirectory pkgDir)
                      `orElse` []
      fromCabal <- case cabalFiles of
        [cf] -> do
          txt <- readUtf8File (pkgDir </> cf) `orElse` ""
          pure (parseHsSourceDirs (puComponent u) txt)
        _ -> pure Nothing
      let guessed = case puComponent u of
            "lib" -> ["src", "lib", "."]
            comp
              | "exe:" `T.isPrefixOf` comp  -> [T.unpack (T.drop 4 comp), "app", "exe", "src"]
              | "test:" `T.isPrefixOf` comp -> [T.unpack (T.drop 5 comp), "test", "tests"]
              | otherwise                   -> ["src"]
          candidates = map (pkgDir </>) (fromMaybe guessed fromCabal)
      dirsExist <- filterM doesDirectoryExist candidates
      let scanDirs = if isJust fromCabal then dirsExist else take 1 dirsExist
      graphs <- mapM discoverUnitGraph scanDirs
      let mods = concatMap fst graphs
          edges = concatMap snd graphs
      tNs <- getMonotonicTimeNSec
      if null mods
        then pure []
        else pure [mkEvent 2 (fromIntegral tNs) SrcGraph ValueReported (PayloadGraphKnown (puId u) mods edges)]
