-- |
-- Module      : Buildr.Utf8
-- Description : Locale-independent text file IO.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Files buildr reads or writes (Haskell sources, .cabal files, buildr.toml,
-- themes, cabal logs) are UTF-8 by definition, whatever the user's locale.
-- @Data.Text.IO.readFile@ decodes with the locale instead, so under
-- @LANG=C@ (common on CI) any non-ASCII character made buildr fail to read
-- its config or silently lose a module graph. Invalid bytes are replaced
-- (U+FFFD) rather than aborting.
module Buildr.Utf8
  ( readUtf8File
  , writeUtf8File
  ) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE

readUtf8File :: FilePath -> IO Text
readUtf8File p = TE.decodeUtf8With TEE.lenientDecode <$> BS.readFile p

writeUtf8File :: FilePath -> Text -> IO ()
writeUtf8File p = BS.writeFile p . TE.encodeUtf8
