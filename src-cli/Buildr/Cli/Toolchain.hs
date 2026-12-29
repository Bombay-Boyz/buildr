-- |
-- Module      : Buildr.Cli.Toolchain
-- Description : Companion binaries and real toolchain identity.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Locates buildr-ghc next to the running executable and asks ghc/cabal for
-- their real versions; history keys never contain invented values.
--
-- Split out of "Buildr.Cli" by responsibility.
module Buildr.Cli.Toolchain
  ( resolveCompanionBinary
  , HistoryCtx (..)
  , detectHistoryCtxFor
  , toolVersion
  , optLevelFromArgs

    -- * Capability Detection
  , CompilerSupport (..)
  , GhcCapabilities (..)
  , parseGhcInfo
  , probeGhcCapabilities
  , probeGhcCapabilitiesFor
  ) where

import Buildr.Cli.Args (parseJobSlots)
import Buildr.Exception (tryIO)
import Control.Concurrent.Async (concurrently)
import Data.ByteString.Char8 qualified as BSC8 ()
import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T (pack, strip, unpack)
import System.Directory
  ( Permissions (executable)
  , canonicalizePath
  , doesFileExist
  , exeExtension
  , findExecutable
  , getCurrentDirectory
  , getPermissions
  )
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (splitDirectories, takeDirectory, (</>))
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Text.Read (readMaybe)

-- | Checks whether a path exists and has its executable permission bit set (R-M12).
isExecutableFile :: FilePath -> IO Bool
isExecutableFile p = do
  exists <- doesFileExist p
  if not exists
    then pure False
    else do
      ePerms <- tryIO (getPermissions p)
      pure (either (const False) executable ePerms)

-- | Safely resolves the absolute canonical path to companion binaries (e.g. buildr-ghc, cabal-buildr).
-- 1. Searches the directory containing the currently executing buildr binary.
-- 2. Checks standard System PATH.
-- 3. Inspects ancestor @dist-newstyle@ directories only if in developer mode (R-M12).
resolveCompanionBinary :: String -> IO FilePath
resolveCompanionBinary binaryName = do
  currentExe <- getExecutablePath
  exeDir <- canonicalizePath (takeDirectory currentExe)
  let exeName = binaryName <> exeExtension
      siblingPath = exeDir </> exeName
  siblingOk <- isExecutableFile siblingPath
  if siblingOk
    then canonicalizePath siblingPath
    else do
      mPath <- findExecutable binaryName
      case mPath of
        Just p -> canonicalizePath p
        Nothing -> do
          distCandidate <- findInDistNewstyle exeDir binaryName exeName
          case distCandidate of
            Just p -> canonicalizePath p
            Nothing -> pure exeName
 where
  findInDistNewstyle dir name exeName
    | "dist-newstyle" `notElem` splitDirectories dir = pure Nothing
    | otherwise = do
        let parent = takeDirectory dir
        if parent == dir
          then pure Nothing
          else do
            let cands =
                  [ parent </> name </> exeName
                  , parent </> name </> "build" </> name </> exeName
                  , parent </> "x" </> name </> "build" </> name </> exeName
                  ]
            firstExe cands >>= \case
              Just p -> pure (Just p)
              Nothing -> findInDistNewstyle parent name exeName
  firstExe [] = pure Nothing
  firstExe (c : cs) = do
    ok <- isExecutableFile c
    if ok then pure (Just c) else firstExe cs

-- | Real toolchain identity used to key timing history.
data HistoryCtx = HistoryCtx
  { hcProject :: !FilePath
  , hcGhcVersion :: !Text
  , hcCabalVersion :: !Text
  , hcOptLevel :: !Text
  -- ^ from the user's own flags, else "cabal-default"
  , hcJobs :: !(Maybe Int)
  -- ^ explicit -j slots, Nothing if implicit/unknown
  }

-- | Asks the tools themselves, honoring an explicit compiler override (@-w@ / @--with-ghc@) (R-M10).
detectHistoryCtxFor :: Maybe FilePath -> [String] -> IO HistoryCtx
detectHistoryCtxFor mGhc cabalArgs = do
  pwd <- getCurrentDirectory
  let ghcCmd = fromMaybe "ghc" mGhc
  -- both tools are asked at once; this sits on the critical path of every build
  (g, c) <- concurrently (toolVersion ghcCmd) (toolVersion "cabal")
  pure (HistoryCtx pwd g c (optLevelFromArgs cabalArgs) (parseJobSlots cabalArgs))

toolVersion :: String -> IO Text
toolVersion tool = do
  r <- tryIO (timeout 10_000_000 (readProcessWithExitCode tool ["--numeric-version"] ""))
  pure $ case r of
    Right (Just (ExitSuccess, out, _)) | (w : _) <- words out -> T.pack w
    _ -> "unknown"

-- | The optimisation level the user asked for, if any; last flag wins.
optLevelFromArgs :: [String] -> Text
optLevelFromArgs = foldl' pick "cabal-default"
 where
  pick acc a
    | a `elem` ["-O0", "--disable-optimization", "--disable-optimisation"] = "-O0"
    | a `elem` ["-O", "-O1", "--enable-optimization", "--enable-optimisation"] = "-O1"
    | a `elem` ["-O2", "--enable-optimization=2", "--enable-optimisation=2"] = "-O2"
    | otherwise = acc

-- | Probed compatibility tier for the host GHC compiler.
-- Unrecognised or older compilers fall back to transparent passthrough rather
-- than guessing flag shapes.
data CompilerSupport
  = SupportFull
  | SupportDegraded !Text
  | SupportUnknown !Text
  deriving stock (Eq, Show)

-- | Capabilities discovered from @ghc --info@ (no version-sniffing assumptions).
data GhcCapabilities = GhcCapabilities
  { gcVersion :: !Text
  , gcSupportsJsonDiags :: !Bool
  , gcSupportsTimings :: !Bool
  , gcSupportsJobserverV2 :: !Bool
  , gcSupport :: !CompilerSupport
  }
  deriving stock (Eq, Show)

parseVerTriplet :: String -> Maybe (Int, Int, Int)
parseVerTriplet str = case span isDigit str of
  ("", _) -> Nothing
  (majS, '.' : r1) -> do
    maj <- readMaybe majS
    case span isDigit r1 of
      ("", _) -> Just (maj, 0, 0)
      (minS, '.' : r2) -> do
        mn <- readMaybe minS
        let patS = takeWhile isDigit r2
        pure (maj, mn, fromMaybe 0 (readMaybe patS))
      (minS, _) -> do
        mn <- readMaybe minS
        pure (maj, mn, 0)
  (majS, _) -> (\maj -> (maj, 0, 0)) <$> readMaybe majS

-- | Purely extracts 'GhcCapabilities' from the output of @ghc --info@.
parseGhcInfo :: Text -> GhcCapabilities
parseGhcInfo infoText =
  let rawPairs :: [(String, String)]
      rawPairs = fromMaybe [] (readMaybe (T.unpack (T.strip infoText)))
      mVer = lookup "Project version" rawPairs
   in case mVer of
        Nothing -> GhcCapabilities "unknown" False False False (SupportUnknown "could not read Project version from ghc --info")
        Just v -> capabilitiesFromVersion v
 where
  capabilitiesFromVersion v = case parseVerTriplet v of
    Nothing ->
      GhcCapabilities
        (T.pack v)
        False
        False
        False
        (SupportUnknown ("unrecognised GHC version format: " <> T.pack v))
    Just (maj, mn, pat)
      | (maj, mn) < (9, 10) ->
          GhcCapabilities
            (T.pack v)
            False
            True
            False
            (SupportDegraded ("GHC " <> T.pack v <> " lacks -fdiagnostics-as-json (requires >= 9.10); falling back to passthrough"))
      | otherwise ->
          GhcCapabilities
            { gcVersion = T.pack v
            , gcSupportsJsonDiags = True
            , gcSupportsTimings = True
            , gcSupportsJobserverV2 = (maj, mn, pat) >= (9, 14, 2)
            , gcSupport = SupportFull
            }

-- | Probes the host @ghc@ via @ghc --info@. Total; never throws.
probeGhcCapabilities :: IO GhcCapabilities
probeGhcCapabilities = probeGhcCapabilitiesFor "ghc"

-- | Probes a specific GHC binary path via @\<ghc\> --info@ with a 10s timeout. Total; never throws (R-L03).
probeGhcCapabilitiesFor :: FilePath -> IO GhcCapabilities
probeGhcCapabilitiesFor ghcBin = do
  r <- tryIO (timeout 10_000_000 (readProcessWithExitCode ghcBin ["--info"] ""))
  pure $ case r of
    Right (Just (ExitSuccess, out, _)) -> parseGhcInfo (T.pack out)
    Right Nothing -> GhcCapabilities "unknown" False False False (SupportUnknown "ghc --info timed out after 10s")
    Right (Just _) -> GhcCapabilities "unknown" False False False (SupportUnknown "ghc --info exited non-zero")
    Left _ -> GhcCapabilities "unknown" False False False (SupportUnknown "ghc not found on PATH")
