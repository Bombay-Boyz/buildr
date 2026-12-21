-- |
-- Module      : Buildr.Platform.Shim
-- Description : Windows atomic copy wrapper shim placement (audit M-05).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Platform.Shim
  ( ensureShim
  ) where

import Buildr.Exception (ignoreSync, trySync)
import Control.Exception (onException)
import Control.Monad (unless)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (copyFile, doesFileExist, getFileSize, getModificationTime, removeFile, renamePath)

-- | Atomically copies @target@ to @dst@ (avoiding Developer Mode / admin
-- privileges required for file symlinks on Windows), skipping when size and
-- mtime are already up to date.
ensureShim :: FilePath -> FilePath -> IO ()
ensureShim target dst = do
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
