-- |
-- Module      : Buildr.Platform.Ipc
-- Description : POSIX Unix-domain-socket IPC transport and private session dirs ().
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Platform.Ipc
  ( PlatformConn (..)
  , resolveIpcPath
  , sessionEndpoint
  , createPrivateSessionDir
  , listenEndpoint
  , openConn
  ) where

import Buildr.Error (IpcError (..))
import Buildr.Exception (ignoreSync, renderException, tryIO, trySync)
import Control.Exception (onException, toException)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import GHC.Conc (threadWaitRead)
import Network.Socket
  ( Family (AF_UNIX)
  , SockAddr (SockAddrUnix)
  , SocketType (Stream)
  , accept
  , bind
  , close
  , connect
  , defaultProtocol
  , listen
  , socket
  , withFdSocket
  )
import Network.Socket.ByteString (recv, sendAll)
import Numeric (showHex)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (ReadMode), withBinaryFile)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Directory qualified as PosixDir
import System.Posix.Files
  ( fileMode
  , fileOwner
  , getSymbolicLinkStatus
  , intersectFileModes
  , isDirectory
  , isSocket
  , isSymbolicLink
  , ownerModes
  , setFileMode
  )
import System.Posix.Types (Fd (..))
import System.Posix.User (getRealUserID)
import System.Timeout (timeout)

-- | One accepted IPC connection: read up to n bytes (empty = EOF), close.
data PlatformConn = PlatformConn
  { pcRecv :: IO BS.ByteString
  , pcClose :: IO ()
  }

-- | Maps a base name to @/tmp/buildr-<name>.sock@ on POSIX.
resolveIpcPath :: String -> FilePath
resolveIpcPath name = "/tmp/buildr-" <> name <> ".sock"

-- | Returns the Unix socket endpoint inside a session directory.
sessionEndpoint :: FilePath -> FilePath
sessionEndpoint sessDir = sessDir </> "ipc.sock"

-- | Creates a unique mode-0700 session directory guarded against symlinks and
-- Unix @sun_path@ overflow.
createPrivateSessionDir :: IO (Either IpcError FilePath)
createPrivateSessionDir = do
  res <- trySync $ do
    uid <- getRealUserID
    mXdg <- lookupEnv "XDG_RUNTIME_DIR"
    tmp <- getTemporaryDirectory
    let preferred = case mXdg of
          Just x | not (null x) -> x </> "buildr"
          _ -> tmp </> ("buildr-" <> show uid)
        shortBase = "/tmp/b-" <> show uid
    eBase <- ensurePrivateParent uid preferred
    case eBase of
      Left err -> pure (Left err)
      Right parent0 ->
        createUniqueSessionDir uid parent0 shortBase (8 :: Int)
  case res of
    Left ex -> pure (Left (IpcSocketCreationFailed "<runtime dir>" (renderException ex)))
    Right v -> pure v
 where
  -- Creates parent directories directly with mode 0700 (no umask TOCTOU, R-M18).
  ensureDirs0700 dir = do
    preStat <- tryIO (getSymbolicLinkStatus dir)
    case preStat of
      Right _ -> pure (Right ())
      Left _ -> do
        let p = takeDirectory dir
        parentRes <- if p == dir || null p then pure (Right ()) else ensureDirs0700 p
        case parentRes of
          Left err -> pure (Left err)
          Right () -> do
            eMk <- tryIO (PosixDir.createDirectory dir ownerModes)
            case eMk of
              Right () -> pure (Right ())
              Left ex
                | isAlreadyExistsError ex -> pure (Right ())
                | otherwise -> pure (Left (IpcSocketCreationFailed dir (renderException (toException ex))))
  ensurePrivateParent uid parent = do
    preStat <- tryIO (getSymbolicLinkStatus parent)
    case preStat of
      Right st
        | isSymbolicLink st ->
            pure (Left (IpcSocketCreationFailed parent "runtime directory is a symlink (refused)"))
      Right st
        | not (isDirectory st) ->
            pure (Left (IpcSocketCreationFailed parent "runtime path is not a directory"))
      _ -> do
        eMk <- ensureDirs0700 parent
        case eMk of
          Left err -> pure (Left err)
          Right () -> do
            st <- getSymbolicLinkStatus parent
            if isSymbolicLink st
              then pure (Left (IpcSocketCreationFailed parent "runtime directory is a symlink (refused)"))
              else
                if not (isDirectory st)
                  then pure (Left (IpcSocketCreationFailed parent "runtime path is not a directory"))
                  else
                    if fileOwner st /= uid
                      then pure (Left (IpcSocketCreationFailed parent "runtime directory is owned by another user"))
                      else do
                        unless (fileMode st `intersectFileModes` 0o077 == 0) (setFileMode parent ownerModes)
                        pure (Right parent)
  sockPathByteLen p = BS.length (TE.encodeUtf8 (T.pack p))
  createUniqueSessionDir _ _ _ 0 =
    pure (Left (IpcSocketCreationFailed "<session dir>" "exhausted retries creating unique session directory"))
  createUniqueSessionDir uid parent0 shortBase attempts = do
    eNonce <- sessionNonce
    case eNonce of
      Left err -> pure (Left err)
      Right nonce -> do
        let candidate = parent0 </> ("s" <> nonce)
        eDir <-
          if sockPathByteLen (candidate </> "ipc.sock") <= 100
            then pure (Right candidate)
            else do
              eShort <- ensurePrivateParent uid shortBase
              pure (fmap (\sb -> sb </> ("s" <> take 24 nonce)) eShort)
        case eDir of
          Left err -> pure (Left err)
          Right dir -> do
            let sockPath = dir </> "ipc.sock"
                byteLen = sockPathByteLen sockPath
            if byteLen > 100
              then pure (Left (IpcSocketCreationFailed sockPath ("Unix socket path exceeds 100 UTF-8 bytes (" <> T.pack (show byteLen) <> ")")))
              else do
                eMk <- tryIO (PosixDir.createDirectory dir ownerModes)
                case eMk of
                  Left ex
                    | isAlreadyExistsError ex -> createUniqueSessionDir uid parent0 shortBase (attempts - 1)
                    | otherwise -> pure (Left (IpcSocketCreationFailed dir (renderException (toException ex))))
                  Right () -> do
                    stDir <- getSymbolicLinkStatus dir
                    if isSymbolicLink stDir || not (isDirectory stDir) || fileOwner stDir /= uid
                      then pure (Left (IpcSocketCreationFailed dir "session directory failed ownership/symlink verification"))
                      else do
                        unless (fileMode stDir `intersectFileModes` 0o077 == 0) (setFileMode dir ownerModes)
                        pure (Right dir)
  sessionNonce = do
    eRand <- trySync (withBinaryFile "/dev/urandom" ReadMode (`BS.hGet` 16))
    let hexBytes :: [Word8] -> String
        hexBytes = concatMap (\b -> let s = showHex b "" in if length s == 1 then '0' : s else s)
    case eRand of
      Right bs | BS.length bs >= 16 -> pure (Right (hexBytes (BS.unpack bs)))
      Right _ -> pure (Left (IpcSocketCreationFailed "/dev/urandom" "insufficient entropy reading session nonce"))
      Left ex -> pure (Left (IpcSocketCreationFailed "/dev/urandom" (renderException ex)))

-- | Creates a listening Unix domain socket endpoint.
-- Checks @lstat@ before unlinking, requires @setFileMode 0o600@ to succeed,
-- and closes the socket on any setup failure (R-H12 / R-M15).
listenEndpoint :: FilePath -> IO (IO (), IO (Maybe PlatformConn), Int -> IO (Maybe PlatformConn), IO (), IO ())
listenEndpoint path = do
  uid <- getRealUserID
  pre <- tryIO (getSymbolicLinkStatus path)
  case pre of
    Right st
      | isSymbolicLink st ->
          ioError (userError ("refusing to unlink symlink at socket path: " <> path))
      | not (isSocket st) ->
          ioError (userError ("refusing to unlink non-socket at socket path: " <> path))
      | fileOwner st /= uid ->
          ioError (userError ("refusing to unlink socket owned by another user: " <> path))
      | otherwise -> removeFile path
    Left _ -> pure ()
  sock <- socket AF_UNIX Stream defaultProtocol
  ( do
      bind sock (SockAddrUnix path)
      setFileMode path (ownerModes `intersectFileModes` 0o600)
      listen sock 128
    )
    `onException` (ignoreSync (close sock) >> ignoreSync (removeFile path))
  let waitReady = withFdSocket sock (threadWaitRead . Fd)
      acceptOne = do
        (c, _) <- accept sock
        pure (PlatformConn (recv c 4096) (close c))
      drainOne us = do
        mReady <- timeout us waitReady
        case mReady of
          Just () -> do
            eConn <- trySync acceptOne
            pure $ case eConn of
              Right c -> Just c
              Left _ -> Nothing
          Nothing -> pure Nothing
      closeL = do
        ignoreSync (close sock)
        ignoreSync (removeFile path)
  pure (waitReady, Just <$> acceptOne, drainOne, closeL, pure ())

-- | Connects to a Unix domain socket endpoint.
openConn :: FilePath -> IO (BS.ByteString -> IO (), IO ())
openConn path = do
  sock <- socket AF_UNIX Stream defaultProtocol
  connect sock (SockAddrUnix path) `onException` close sock
  pure (sendAll sock, close sock)
