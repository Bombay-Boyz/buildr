-- |
-- Module      : Buildr.Platform.Terminal
-- Description : Windows Console API VT initialization (audit M-05).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Platform.Terminal
  ( isWindowsHost
  , enableVirtualTerminalProcessing
  ) where

import Data.Bits ((.|.))
import Data.Word (Word32)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, intPtrToPtr, nullPtr)
import Foreign.Storable (peek)

-- | 'True' on Windows hosts.
isWindowsHost :: Bool
isWindowsHost = True

-- | Enables @ENABLE_VIRTUAL_TERMINAL_PROCESSING@ for stdout and stderr.
enableVirtualTerminalProcessing :: IO Bool
enableVirtualTerminalProcessing = do
  outOk <- enableOnHandle sTD_OUTPUT_HANDLE
  _ <- enableOnHandle sTD_ERROR_HANDLE
  pure outOk
  where
    sTD_OUTPUT_HANDLE :: Word32
    sTD_OUTPUT_HANDLE = 0xFFFFFFF5 -- (DWORD)-11
    sTD_ERROR_HANDLE :: Word32
    sTD_ERROR_HANDLE = 0xFFFFFFF4 -- (DWORD)-12
    eNABLE_VIRTUAL_TERMINAL_PROCESSING :: Word32
    eNABLE_VIRTUAL_TERMINAL_PROCESSING = 0x0004
    invalidHandle :: Ptr ()
    invalidHandle = intPtrToPtr (-1)
    enableOnHandle stdId = do
      h <- c_GetStdHandle stdId
      if h == nullPtr || h == invalidHandle
        then pure False
        else alloca $ \modePtr -> do
          got <- c_GetConsoleMode h modePtr
          if got == 0
            then pure False
            else do
              cur <- peek modePtr
              set <- c_SetConsoleMode h (cur .|. eNABLE_VIRTUAL_TERMINAL_PROCESSING)
              pure (set /= 0)

foreign import ccall "windows.h GetStdHandle"
  c_GetStdHandle :: Word32 -> IO (Ptr ())

foreign import ccall "windows.h GetConsoleMode"
  c_GetConsoleMode :: Ptr () -> Ptr Word32 -> IO CInt

foreign import ccall "windows.h SetConsoleMode"
  c_SetConsoleMode :: Ptr () -> Word32 -> IO CInt
