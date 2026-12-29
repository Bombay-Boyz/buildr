-- |
-- Module      : Buildr.Cli.Tui
-- Description : Interactive TUI state, keys and live render loop.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- TUI state machine, raw key reading, the interactive input loop and
-- the in-place live frame renderer.
--
-- Split out of "Buildr.Cli" by responsibility.
module Buildr.Cli.Tui
  ( TuiState (..)
  , defaultTuiState
  , KeyEvent (..)
  , handleTuiKey
  , readKeyNonBlocking
  , LiveConsole
  , newLiveConsole
  , consolePrintAbove
  , consoleClear
  , consoleNotify
  ) where

import Buildr.Caps (TerminalDimensions)
import Buildr.Exception (tryIO)
import Buildr.Grammar (ViewMode (ViewDashboard, ViewGraph, ViewMosaic, ViewZen))
import Buildr.Terminal.Sanitize (SafeText, unSafeText)
import Control.Concurrent.MVar
  ( MVar
  , modifyMVar_
  , newEmptyMVar
  , newMVar
  , tryPutMVar
  )
import Control.Monad (void)
import Data.ByteString.Char8 qualified as BSC8 ()
import Data.Text (Text)
import Data.Text qualified as T (isSuffixOf, pack)
import Data.Text.IO qualified as TIO (hPutStr)
import System.IO (Handle, hFlush, hReady, isEOF, stdin)

-- | TUI state managed by background renderer and interactive input thread.
data TuiState = TuiState
  { tsViewMode :: !ViewMode
  , tsShowWarnings :: !Bool
  , tsShowRawGhc :: !Bool
  , tsSelectedRow :: !Int
  , tsDetached :: !Bool
  , tsDimensions :: !TerminalDimensions
  }
  deriving stock (Eq, Show)

-- | Default initial state for the interactive TUI.
defaultTuiState :: TerminalDimensions -> ViewMode -> TuiState
defaultTuiState dims mode =
  TuiState
    { tsViewMode = mode
    , tsShowWarnings = True
    , tsShowRawGhc = False
    , tsSelectedRow = 0
    , tsDetached = False
    , tsDimensions = dims
    }

-- | Keyboard event parsed from raw terminal input.
data KeyEvent
  = KeyUp
  | KeyDown
  | KeyEnter
  | KeyChar !Char
  | KeyOther
  deriving stock (Eq, Show)

-- | Pure state transition for interactive key events.
handleTuiKey :: KeyEvent -> TuiState -> TuiState
handleTuiKey ev s = case ev of
  KeyChar 'g' -> s{tsViewMode = ViewGraph}
  KeyChar 'd' -> s{tsViewMode = ViewDashboard}
  KeyChar 'm' -> s{tsViewMode = ViewMosaic}
  KeyChar 'z' -> s{tsViewMode = ViewZen}
  KeyChar 't' -> s{tsShowWarnings = not (tsShowWarnings s)}
  KeyChar 'r' -> s{tsShowRawGhc = not (tsShowRawGhc s)}
  KeyUp -> s{tsSelectedRow = max 0 (tsSelectedRow s - 1)}
  KeyDown -> s{tsSelectedRow = tsSelectedRow s + 1}
  KeyChar 'q' -> s{tsDetached = True}
  _ -> s

-- | Non-blocking key event reader.
-- Handles EOF cleanly without crashing, and drains complete CSI/SS3 escape
-- sequences so trailing parameter digits never leak as keypresses (R-H05).
readKeyNonBlocking :: IO (Maybe KeyEvent)
readKeyNonBlocking = do
  eReady <- tryIO (hReady stdin)
  case eReady of
    Left _ -> pure Nothing
    Right False -> pure Nothing
    Right True -> do
      eEof <- tryIO isEOF
      case eEof of
        Right False -> do
          eChar <- tryIO getChar
          case eChar of
            Left _ -> pure Nothing
            Right '\n' -> pure (Just KeyEnter)
            Right '\r' -> pure (Just KeyEnter)
            Right '\ESC' -> readEscSequence
            Right c -> pure (Just (KeyChar c))
        _ -> pure Nothing
 where
  readEscSequence = do
    r2 <- tryIO (hReady stdin)
    case r2 of
      Right True -> do
        ec2 <- tryIO getChar
        case ec2 of
          Right '[' -> readCsi []
          Right 'O' -> do
            r3 <- tryIO (hReady stdin)
            case r3 of
              Right True -> do
                ec3 <- tryIO getChar
                pure $ case ec3 of
                  Right 'A' -> Just KeyUp
                  Right 'B' -> Just KeyDown
                  _ -> Just KeyOther
              _ -> pure (Just KeyOther)
          Right _ -> pure (Just KeyOther)
          Left _ -> pure (Just (KeyChar '\ESC'))
      _ -> pure (Just (KeyChar '\ESC'))
  readCsi acc = do
    r <- tryIO (hReady stdin)
    case r of
      Right True -> do
        ec <- tryIO getChar
        case ec of
          Right ch
            | ch >= '@' && ch <= '~' ->
                pure $ case (reverse acc, ch) of
                  ([], 'A') -> Just KeyUp
                  ([], 'B') -> Just KeyDown
                  _ -> Just KeyOther
            | length acc >= 16 -> pure (Just KeyOther)
            | otherwise -> readCsi (ch : acc)
          Left _ -> pure (Just KeyOther)
      _ -> pure (Just KeyOther)

-- | Owner of the in-place live frame: the target human output handle, how
-- many lines are painted now, and the "something changed" signal for the
-- renderer. Every write to the terminal during a live build goes through it,
-- so permanent output (diagnostics) is printed /above/ the frame instead of
-- being painted over, and the frame can be erased before the summary (VIS-5,
-- Rule 7).
data LiveConsole = LiveConsole !Handle !(MVar Int) !(MVar ())

newLiveConsole :: Handle -> IO LiveConsole
newLiveConsole h = LiveConsole h <$> newMVar 0 <*> newEmptyMVar

-- | Wakes the renderer: the model changed. Never blocks.
consoleNotify :: LiveConsole -> IO ()
consoleNotify (LiveConsole _ _ dirty) = void (tryPutMVar dirty ())

eraseFrame :: Int -> Text
eraseFrame n
  | n <= 0 = ""
  | n == 1 = "\r\ESC[J"
  | otherwise = "\r\ESC[" <> T.pack (show (n - 1)) <> "A\ESC[J"

-- | Erases the frame, prints sanitized @txt@ permanently, and leaves the frame
-- to be repainted below it on the next tick. Accepts only 'SafeText' so raw
-- compiler/build output cannot inject terminal escape sequences.
consolePrintAbove :: LiveConsole -> SafeText -> IO ()
consolePrintAbove (LiveConsole h v _) safe = modifyMVar_ v $ \n -> do
  let txt = unSafeText safe
  TIO.hPutStr h (eraseFrame n <> txt <> (if "\n" `T.isSuffixOf` txt then "" else "\n"))
  hFlush h
  pure 0

-- | Erases the live frame entirely (end of build).
consoleClear :: LiveConsole -> IO ()
consoleClear (LiveConsole h v _) = modifyMVar_ v $ \n -> do
  TIO.hPutStr h (eraseFrame n) >> hFlush h
  pure 0
