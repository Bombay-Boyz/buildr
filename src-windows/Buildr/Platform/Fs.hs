-- |
-- Module      : Buildr.Platform.Fs
-- Description : Windows file-mode and durability no-op stubs (audit M-05).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Platform.Fs
  ( PlatformMode
  , captureFileMode
  , applyFileMode
  , syncFile
  , syncDir
  ) where

-- | Opaque placeholder file mode on Windows.
type PlatformMode = ()

-- | No-op on Windows (returns 'Nothing').
captureFileMode :: FilePath -> IO (Maybe PlatformMode)
captureFileMode _ = pure Nothing

-- | No-op on Windows.
applyFileMode :: FilePath -> PlatformMode -> IO ()
applyFileMode _ _ = pure ()

-- | No-op on Windows.
syncFile :: FilePath -> IO ()
syncFile _ = pure ()

-- | No-op on Windows.
syncDir :: FilePath -> IO ()
syncDir _ = pure ()
