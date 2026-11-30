{-# OPTIONS_GHC -w #-}
module System.Win32.NamedPipes where
import Foreign.Ptr (Ptr)
import System.Win32.File
import System.Win32.Types
type LPSECURITY_ATTRIBUTES = Ptr SECURITY_ATTRIBUTES
type OpenMode = UINT
type PipeMode = UINT
createNamedPipe :: String -> OpenMode -> PipeMode -> DWORD -> DWORD -> DWORD -> DWORD -> Maybe LPSECURITY_ATTRIBUTES -> IO HANDLE
createNamedPipe = undefined
pIPE_UNLIMITED_INSTANCES :: DWORD
pIPE_UNLIMITED_INSTANCES = undefined
pIPE_ACCESS_INBOUND, pIPE_ACCESS_DUPLEX :: OpenMode
pIPE_ACCESS_INBOUND = undefined
pIPE_ACCESS_DUPLEX = undefined
pIPE_TYPE_BYTE, pIPE_READMODE_BYTE, pIPE_WAIT, pIPE_REJECT_REMOTE_CLIENTS :: PipeMode
pIPE_TYPE_BYTE = undefined
pIPE_READMODE_BYTE = undefined
pIPE_WAIT = undefined
pIPE_REJECT_REMOTE_CLIENTS = undefined
connect :: String -> AccessMode -> ShareMode -> Maybe LPSECURITY_ATTRIBUTES -> CreateMode -> FileAttributeOrFlag -> Maybe HANDLE -> IO HANDLE
connect = undefined
