{-# OPTIONS_GHC -w #-}
module System.Win32.File (AccessMode, ShareMode, CreateMode, FileAttributeOrFlag, SECURITY_ATTRIBUTES, closeHandle, gENERIC_WRITE, oPEN_EXISTING) where
import System.Win32.Types
type AccessMode = UINT
type ShareMode = UINT
type CreateMode = UINT
type FileAttributeOrFlag = UINT
data SECURITY_ATTRIBUTES
closeHandle :: HANDLE -> IO ()
closeHandle = undefined
gENERIC_WRITE :: AccessMode
gENERIC_WRITE = undefined
oPEN_EXISTING :: CreateMode
oPEN_EXISTING = undefined
