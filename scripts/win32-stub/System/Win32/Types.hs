{-# OPTIONS_GHC -w #-}
-- Type-only stub of Win32-2.14.2.2 System.Win32.Types (signatures from the docs).
module System.Win32.Types (HANDLE, DWORD, UINT, ErrCode, getLastError, hANDLEToHandle, nullPtr) where
import Data.Word (Word32)
import Foreign.Ptr (Ptr, nullPtr)
import System.IO (Handle)
type HANDLE = Ptr ()
type DWORD = Word32
type UINT = Word32
type ErrCode = DWORD
getLastError :: IO ErrCode
getLastError = undefined
hANDLEToHandle :: HANDLE -> IO Handle
hANDLEToHandle = undefined
