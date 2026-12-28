-- |
-- Module      : Main
-- Description : Stdin fuzz harness for Event Protocol v1, IPC framing, and GHC output classification (audit M-13 / §6.3).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Reads arbitrary bytes from @stdin@ and strictly evaluates:
--
-- 1. 'decodeEventLine' on the whole buffer and each newline-delimited line.
-- 2. 'feedIpcBuffer' in both whole-buffer and 1-byte streaming mode, checking
--    that pending buffer memory stays bounded by 'maxIpcFrameBytes'.
-- 3. 'classifyGhcLine' on both stdout and stderr streams using lenient UTF-8.
module Main (main) where

import Buildr.Event.Protocol (decodeEventLine)
import Buildr.Ghc.Output (GhcOutputStream (..), classifyGhcLine)
import Buildr.Ipc (IpcReader (..), emptyIpcReader, feedIpcBuffer, maxIpcFrameBytes)
import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC8
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TEE
import System.Exit (exitFailure)

main :: IO ()
main = do
  raw <- BS.getContents
  -- 1. Whole-buffer and per-line Event Protocol v1 JSON decoding.
  _ <- evaluate (length (show (decodeEventLine raw)))
  let rawLines = BSC8.split '\n' raw
  mapM_ (\ln -> evaluate (length (show (decodeEventLine ln)))) rawLines

  -- 2. Bounded IPC framing: whole-chunk and single-byte chunk delivery.
  let (evsWhole, stWhole) = feedIpcBuffer emptyIpcReader raw
      (evsByte, stByte) =
        foldl'
          (\(acc, st) b -> let (es, st') = feedIpcBuffer st (BS.singleton b) in (acc <> es, st'))
          ([], emptyIpcReader)
          (BS.unpack (BS.take 65536 raw))
  _ <- evaluate (length (show evsWhole) + irMalformed stWhole + irOversized stWhole + irOutOfOrder stWhole)
  _ <- evaluate (length (show evsByte) + irMalformed stByte + irOversized stByte + irOutOfOrder stByte)
  unless (BS.length (irPending stWhole) <= maxIpcFrameBytes) exitFailure
  unless (BS.length (irPending stByte) <= maxIpcFrameBytes) exitFailure

  -- 3. GHC stdout/stderr line classifier (lenient UTF-8 for adversarial bytes).
  let txt = TE.decodeUtf8With TEE.lenientDecode raw
  mapM_
    ( \ln -> do
        _ <- evaluate (length (show (classifyGhcLine GhcStreamStdout ln)))
        _ <- evaluate (length (show (classifyGhcLine GhcStreamStderr ln)))
        pure ()
    )
    (T.lines txt)
