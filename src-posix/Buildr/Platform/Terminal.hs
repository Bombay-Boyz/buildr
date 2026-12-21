-- |
-- Module      : Buildr.Platform.Terminal
-- Description : POSIX terminal platform hooks (audit M-05).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Platform.Terminal
  ( isWindowsHost
  , enableVirtualTerminalProcessing
  ) where

-- | 'False' on POSIX hosts.
isWindowsHost :: Bool
isWindowsHost = False

-- | Always 'True' on POSIX hosts (terminals handle VT sequences natively).
enableVirtualTerminalProcessing :: IO Bool
enableVirtualTerminalProcessing = pure True
