-- |
-- Module      : Buildr.Exception
-- Description : Centralised exception policy ensuring async exceptions are never swallowed.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Owns exception catching across @buildr@ so asynchronous exceptions
-- ('Control.Exception.AsyncCancelled', timeouts, @UserInterrupt@) always
-- propagate promptly instead of being converted into misleading I/O failures.
module Buildr.Exception
  ( trySync
  , tryIO
  , handleIO
  , ignoreIO
  , ignoreSync
  , renderException
  ) where

import Control.Exception
  ( IOException
  , SomeAsyncException
  , SomeException
  , catch
  , displayException
  , fromException
  , handle
  , throwIO
  , try
  )
import Data.Text (Text)
import qualified Data.Text as T

-- | Catches synchronous exceptions only; asynchronous exceptions
-- ('SomeAsyncException') are re-thrown immediately.
trySync :: IO a -> IO (Either SomeException a)
trySync act =
  (Right <$> act) `catch` \(ex :: SomeException) ->
    case fromException ex :: Maybe SomeAsyncException of
      Just _  -> throwIO ex
      Nothing -> pure (Left ex)

-- | Catches only 'IOException' values.
tryIO :: IO a -> IO (Either IOException a)
tryIO = try

-- | Handles only 'IOException' values.
handleIO :: (IOException -> IO a) -> IO a -> IO a
handleIO = handle

-- | Best-effort cleanup ignoring 'IOException' without masking async exceptions.
ignoreIO :: IO () -> IO ()
ignoreIO act = act `catch` \(_ :: IOException) -> pure ()

-- | Best-effort cleanup ignoring synchronous exceptions while always
-- propagating asynchronous exceptions ('SomeAsyncException').
ignoreSync :: IO () -> IO ()
ignoreSync act =
  act `catch` \(ex :: SomeException) ->
    case fromException ex :: Maybe SomeAsyncException of
      Just _  -> throwIO ex
      Nothing -> pure ()

-- | Human-readable rendering for user-facing error messages (never raw 'show').
renderException :: SomeException -> Text
renderException = T.pack . displayException
