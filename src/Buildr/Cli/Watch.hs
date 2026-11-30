-- |
-- Module      : Buildr.Cli.Watch
-- Description : Watch-mode source scanning.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure source/ignore predicates and modification-time scanning for @buildr watch@ (§18).
--
-- Split out of "Buildr.Cli" by responsibility (audit R-10).
module Buildr.Cli.Watch
  ( isSourceFile
  , shouldIgnoreDirectory
  , scanSourceModTimes
  , hasFileChanges
  ) where

import Control.Monad ( foldM )
import Data.Time.Clock ( UTCTime )
import System.Directory
    ( doesDirectoryExist, getModificationTime, listDirectory )
import System.FilePath ( (</>), takeExtension, takeFileName )
import qualified Data.ByteString.Char8 as BSC8 ()
import qualified Data.Map.Strict as Map ( Map, insert, empty )

-- | Purely checks if a file is a source or project configuration file watched by buildr (§18).
isSourceFile :: FilePath -> Bool
isSourceFile fp =
  let ext = takeExtension fp
      base = takeFileName fp
  in (ext `elem` [".hs", ".lhs", ".cabal", ".toml"])
     || (base `elem` ["cabal.project", "cabal.project.local", "buildr.toml"])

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
