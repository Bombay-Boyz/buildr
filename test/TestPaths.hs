-- |
-- Module      : TestPaths
-- Description : Explicit fixture path resolution that fails loudly when assets are missing.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Resolves repository-relative test fixtures, examples, and spec documents
-- against @BUILDR_TEST_ROOT@ (defaulting to @.@), ensuring tests run from an
-- unpacked @sdist@ tarball and fail loudly instead of silently skipping when
-- a required asset is absent.
module TestPaths
  ( fixture
  , requireFixture
  ) where

import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

-- | Resolves @relPath@ against @BUILDR_TEST_ROOT@ (default @"."@).
fixture :: FilePath -> IO FilePath
fixture relPath = do
  mRoot <- lookupEnv "BUILDR_TEST_ROOT"
  let root = case mRoot of
        Just r | not (null r) -> r
        _                     -> "."
  pure (root </> relPath)

-- | Like 'fixture', but fails with an explicit 'IOException' if the file does
-- not exist so packaging/sdist regressions can never be masked by a skip.
requireFixture :: FilePath -> IO FilePath
requireFixture relPath = do
  p <- fixture relPath
  exists <- doesFileExist p
  if exists
    then pure p
    else ioError (userError ("missing required test fixture: " <> p <> " (rel: " <> relPath <> ")"))
