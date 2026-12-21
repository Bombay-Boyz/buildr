{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- |
-- Module      : Buildr.Terminal.Sanitize
-- Description : Opaque terminal-safe text and allow-list escape-sequence sanitizer.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Prevents terminal escape-sequence injection (OSC 52 clipboard writes, OSC 0
-- title spoofing, cursor movement, single-byte CSI U+009B, bare CR overwrites)
-- from untrusted build output or compiler diagnostics.
--
-- Unsafe 'Text' cannot reach console-printing choke points: callers must
-- pass through 'sanitize', 'sanitizeChunk', or 'flushSan' to obtain 'SafeText'.
module Buildr.Terminal.Sanitize
  ( SafeText
  , unSafeText
  , SanitizePolicy (..)
  , sanitize
  , sanitizeLine
  , SanState
  , initialSanState
  , sanitizeChunk
  , flushSan
  , isSgrSequence
  ) where

import Data.Char (isControl, isDigit)
import Data.Text (Text)
import qualified Data.Text as T

-- | Terminal-safe text whose constructor is intentionally hidden.
-- Only printable characters, @\\t@, @\\n@, and (under 'SgrOnly') validated
-- SGR sequences (@ESC [ <digits;:> m@, max 64 parameter bytes) may appear.
newtype SafeText = SafeText { unSafeText :: Text }
  deriving stock (Eq, Show)
  deriving newtype (Semigroup, Monoid)

-- | Filtering policy for control and escape sequences.
data SanitizePolicy
  = SgrOnly   -- ^ Preserve validated SGR colour/style sequences; neutralise everything else.
  | StripAll  -- ^ Strip even SGR sequences (for @NO_COLOR@ or non-TTY logs).
  deriving stock (Eq, Show)

-- | Maximum length accepted for the parameter bytes of an SGR sequence.
maxSgrParamsLen :: Int
maxSgrParamsLen = 64

-- | Total, pure, idempotent escape-sequence sanitizer.
--
--   * Printable characters, @\\t@, and @\\n@ pass through unchanged.
--   * Validated SGR (@ESC [ <0-9;:>{0..64} m@) passes under 'SgrOnly' and is
--     dropped under 'StripAll'.
--   * Any other @ESC@ is rendered inert as the literal two-character text @^[*.
--   * Bare @\\r@ is dropped so compiler output cannot overwrite prior lines.
--   * Every other C0, DEL, or C1 control character (including U+009B CSI) is
--     replaced with @U+FFFD@.
sanitize :: SanitizePolicy -> Text -> SafeText
sanitize pol = SafeText . T.concat . go
  where
    go t
      | T.null t = []
      | otherwise =
          let (plain, rest) = T.span isPlain t
          in plain : case T.uncons rest of
               Nothing          -> []
               Just ('\ESC', r) -> case takeSgr r of
                 Just (ps, r') ->
                   case pol of
                     SgrOnly  -> ("\ESC[" <> ps <> "m") : go r'
                     StripAll -> go r'
                 Nothing -> "^[" : go r
               Just ('\r', r) -> go r
               Just (_, r)    -> "\xFFFD" : go r

    isPlain c = c == '\n' || c == '\t' || not (isControl c)

-- | Convenience alias for single-line sanitization.
sanitizeLine :: SanitizePolicy -> Text -> SafeText
sanitizeLine = sanitize

-- | Parses the tail immediately after @\\ESC@ if it is a valid SGR sequence.
takeSgr :: Text -> Maybe (Text, Text)
takeSgr t = do
  ('[', r) <- T.uncons t
  let (ps, r1) = T.span isSgrParam r
  if T.compareLength ps maxSgrParamsLen == GT
    then Nothing
    else do
      ('m', r2) <- T.uncons r1
      pure (ps, r2)

isSgrParam :: Char -> Bool
isSgrParam c = isDigit c || c == ';' || c == ':'

-- | Returns 'True' iff the text following an @\\ESC@ starts with a valid SGR sequence
-- and contains no unescaped trailing control bytes before @m@.
isSgrSequence :: Text -> Bool
isSgrSequence t = case takeSgr t of
  Just _  -> True
  Nothing -> False

-- | Streaming state for chunked console forwarding so a valid SGR sequence
-- split across two read buffers is preserved rather than mangled into @^[*.
newtype SanState = SanState { ssPending :: Text }
  deriving stock (Eq, Show)

-- | Initial empty streaming sanitizer state.
initialSanState :: SanState
initialSanState = SanState T.empty

-- | Sanitizes the next chunk while holding back a potentially incomplete
-- trailing @ESC@ / @ESC [ <params>@ prefix (bounded to @maxSgrParamsLen + 2@).
sanitizeChunk :: SanitizePolicy -> SanState -> Text -> (SafeText, SanState)
sanitizeChunk pol (SanState prev) chunk =
  let combined = prev <> chunk
      (ready, pending) = splitIncompleteSgr combined
  in (sanitize pol ready, SanState pending)

-- | Flushes any buffered trailing prefix at end-of-stream.
flushSan :: SanitizePolicy -> SanState -> SafeText
flushSan pol (SanState prev) = sanitize pol prev

-- | Splits off a trailing incomplete @ESC@ or @ESC [ <digits;:>*@ sequence
-- if it could still become a valid SGR sequence in the next chunk.
-- Bounds the held prefix to @maxSgrParamsLen + 2@ bytes so memory stays O(1).
splitIncompleteSgr :: Text -> (Text, Text)
splitIncompleteSgr t =
  case T.breakOnEnd "\ESC" t of
    (prefix, afterEsc)
      | T.null prefix -> (t, T.empty)
      | T.null afterEsc -> (T.dropEnd 1 prefix, "\ESC")
      | otherwise ->
          case T.uncons afterEsc of
            Just ('[', ps)
              | T.all isSgrParam ps && T.compareLength ps maxSgrParamsLen /= GT ->
                  (T.dropEnd 1 prefix, "\ESC" <> afterEsc)
            _ -> (t, T.empty)
