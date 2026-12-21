-- |
-- Module      : Buildr.Terminal
-- Description : Terminal dimensions, SIGWINCH resizing, capability detection, and advanced VT sequences.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Terminal
  ( -- * Terminal Dimensions & Resizing
    TerminalDimensions (..)
  , defaultDimensions
  , getTerminalDimensions
  , effectiveViewMode
  , calculateDynamicBarWidth
  , targetRenderFps
  , renderMinIntervalNs
  , renderMinIntervalMs
  , estimateCpuUsageAtTargetFps
  , truncateToCols
  , visibleWidth
  , charCellWidth
  , paintFrame
  , configureLocaleSafeIO
  , tolerantInput
    -- * Terminal Capabilities
  , TerminalCaps (..)
  , defaultCaps
  , detectTerminalCaps
  , pureDetectCaps
  , pureDetectColorDepth
  , isWindowsHost
  , enableVirtualTerminalProcessing
    -- * Advanced VT Sequences
  , TaskbarState (..)
  , formatOsc8Link
  , formatFileHyperlink
  , formatDocHyperlink
  , formatUndercurl
  , formatOsc9Progress
    -- * Enhanced Diagnostic Rendering
  , formatDiagnosticWithCaps
  ) where

import Buildr.Caps
  ( TaskbarState (..)
  , TerminalCaps (..)
  , TerminalDimensions (..)
  , calculateDynamicBarWidth
  , defaultCaps
  , defaultDimensions
  , effectiveViewMode
  , estimateCpuUsageAtTargetFps
  , formatDiagnosticWithCaps
  , formatDocHyperlink
  , formatFileHyperlink
  , formatOsc8Link
  , formatOsc9Progress
  , formatUndercurl
  , pureDetectCaps
  , pureDetectColorDepth
  , renderMinIntervalMs
  , renderMinIntervalNs
  , targetRenderFps
  )
import Buildr.Exception (tryIO)
import Buildr.Platform.Terminal (enableVirtualTerminalProcessing, isWindowsHost)
import Buildr.Width (charCellWidth, paintFrame, truncateToCols, visibleWidth)
import Data.Char (toUpper)
import System.Console.Terminal.Size (Window (..))
import qualified System.Console.Terminal.Size as TS (size)
import System.Environment (getEnvironment)
import System.IO
  ( Handle
  , hSetEncoding
  , localeEncoding
  , mkTextEncoding
  , stderr
  , stdout
  )

-- | Reads current terminal dimensions dynamically via the ioctl/TIOCGWINSZ boundary.
getTerminalDimensions :: IO TerminalDimensions
getTerminalDimensions = do
  mWin <- (TS.size :: IO (Maybe (Window Int)))
  case mWin of
    Just (Window h w) | h > 0 && w > 0 -> pure (TerminalDimensions h w)
    _                                  -> pure defaultDimensions

-- | Never crash on a character the locale cannot encode.
configureLocaleSafeIO :: IO ()
configureLocaleSafeIO = do
  let name = takeWhile (/= '/') (show localeEncoding)
  if map toUpper (filter (/= '-') name) `elem` ["UTF8", "UTF16", "UTF32"]
    then pure ()
    else do
      r <- tryIO (mkTextEncoding (name <> "//TRANSLIT"))
      case r of
        Right enc -> mapM_ (`hSetEncoding` enc) [stdout, stderr]
        Left _    -> pure ()

-- | For handles buildr reads from other programs (GHC, cabal): bytes the
-- locale cannot decode are carried through instead of aborting the read.
tolerantInput :: Handle -> IO ()
tolerantInput h = do
  let name = takeWhile (/= '/') (show localeEncoding)
  r <- tryIO (mkTextEncoding (name <> "//ROUNDTRIP"))
  either (const (pure ())) (hSetEncoding h) r

-- | Detects terminal capabilities from environment variables.
detectTerminalCaps :: IO TerminalCaps
detectTerminalCaps = pureDetectCaps <$> getEnvironment
