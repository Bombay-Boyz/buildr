-- |
-- Module      : Buildr.Platform.Shim
-- Description : POSIX atomic symlink wrapper shim placement ().
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Platform.Shim
  ( ensureShim
  ) where

import Buildr.Exception (ignoreIO, trySync)
import Control.Exception (onException)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createFileLink, getSymbolicLinkTarget, removeFile, renamePath)

-- | Atomically creates or updates a symlink at @dst@ pointing to @target@,
-- cleaning up the temporary symlink if rename fails (R-L05).
ensureShim :: FilePath -> FilePath -> IO ()
ensureShim target dst = do
  current <- trySync (getSymbolicLinkTarget dst)
  case current of
    Right t | t == target -> pure ()
    _ -> do
      n <- getMonotonicTimeNSec
      let tmp = dst <> ".tmp" <> show n
      createFileLink target tmp
      renamePath tmp dst `onException` ignoreIO (removeFile tmp)
