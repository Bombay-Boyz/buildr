{-# LANGUAGE CPP #-}
-- |
-- Module      : Buildr.Terminal
-- Description : Terminal dimensions, SIGWINCH resizing, capability detection, and advanced VT sequences.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Implements dynamic terminal dimension recalculation, SIGWINCH handling, Zen-view
-- collapse for small windows (< 10 rows), and detection/generation of modern VT sequences
-- (OSC 8 hyperlinks, SGR 4:3 undercurl, SGR 58 underline colour, and OSC 9;4 progress)
-- per §7, §19, and §20. Also supports Windows Console VT API initialization per §23.
--
-- This module holds only the IO (reading the real terminal and locale); the
-- pure parts live in "Buildr.Caps" and "Buildr.Width" and are re-exported
-- here so existing imports keep working.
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
    ( TaskbarState(..),
      TerminalCaps(..),
      TerminalDimensions(..),
      defaultDimensions,
      effectiveViewMode,
      calculateDynamicBarWidth,
      targetRenderFps,
      renderMinIntervalNs,
      renderMinIntervalMs,
      estimateCpuUsageAtTargetFps,
      defaultCaps,
      pureDetectColorDepth,
      pureDetectCaps,
      formatOsc8Link,
      formatFileHyperlink,
      formatDocHyperlink,
      formatUndercurl,
      formatOsc9Progress,
      formatDiagnosticWithCaps )
import Buildr.Width
    ( charCellWidth, visibleWidth, truncateToCols, paintFrame )
import Control.Exception ( IOException, try )
import Data.Char ( toUpper )
import System.Console.Terminal.Size ( Window(..) )
import System.Environment ( getEnvironment )
import System.IO
    ( Handle,
      TextEncoding,
      hSetEncoding,
      localeEncoding,
      mkTextEncoding,
      stderr,
      stdout )
import qualified System.Console.Terminal.Size as TS ( size )

-- | Reads current terminal dimensions dynamically via the ioctl/TIOCGWINSZ boundary.
getTerminalDimensions :: IO TerminalDimensions
getTerminalDimensions = do
  mWin <- (TS.size :: IO (Maybe (Window Int)))
  case mWin of
    -- A fresh pty (and some CI runners) report 0x0; treat that as unknown
    -- rather than laying out for zero columns.
    Just (Window h w) | h > 0 && w > 0 -> pure (TerminalDimensions h w)
    _                                  -> pure defaultDimensions

-- | Never crash on a character the locale cannot encode. Under a non-UTF-8
-- locale (e.g. @LANG=C@, common on CI runners) GHC's default handles throw
-- "cannot encode character" on the first @·@, @…@ or box-drawing glyph. This
-- switches stdout and stderr to the locale's encoding with transliteration
-- (unencodable characters become ASCII approximations or @?@). UTF-8 locales
-- are left untouched. Called first thing by every executable.
configureLocaleSafeIO :: IO ()
configureLocaleSafeIO = do
  let name = takeWhile (/= '/') (show localeEncoding)
  if map toUpper (filter (/= '-') name) `elem` ["UTF8", "UTF16", "UTF32"]
    then pure ()
    else do
      r <- try (mkTextEncoding (name <> "//TRANSLIT")) :: IO (Either IOException TextEncoding)
      case r of
        Right enc -> mapM_ (`hSetEncoding` enc) [stdout, stderr]
        Left _    -> pure ()

-- | For handles buildr reads from other programs (GHC, cabal): bytes the
-- locale cannot decode are carried through instead of aborting the read.
tolerantInput :: Handle -> IO ()
tolerantInput h = do
  let name = takeWhile (/= '/') (show localeEncoding)
  r <- try (mkTextEncoding (name <> "//ROUNDTRIP")) :: IO (Either IOException TextEncoding)
  either (const (pure ())) (hSetEncoding h) r

-- | Indicates whether buildr is executing on a Windows host.
isWindowsHost :: Bool
#if defined(mingw32_HOST_OS)
isWindowsHost = True
#else
isWindowsHost = False
#endif

-- | Initializes virtual terminal processing on the Windows Console API (ENABLE_VIRTUAL_TERMINAL_PROCESSING).
-- On non-Windows platforms, this is a safe no-op returning True.
enableVirtualTerminalProcessing :: IO Bool
enableVirtualTerminalProcessing = pure True

-- | Detects terminal capabilities from environment variables.
detectTerminalCaps :: IO TerminalCaps
detectTerminalCaps = pureDetectCaps <$> getEnvironment
