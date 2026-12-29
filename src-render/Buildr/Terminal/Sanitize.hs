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

import Data.Char (GeneralCategory (Format), generalCategory, isControl, isDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

-- | Terminal-safe text whose constructor is intentionally hidden.
-- Only printable characters, @\\t@, @\\n@, and (under 'SgrOnly') validated
-- SGR sequences (@ESC [ <digits;:> m@, max 64 parameter bytes) may appear.
newtype SafeText = SafeText {unSafeText :: Text}
  deriving stock (Eq, Show)
  deriving newtype (Semigroup, Monoid)

-- | Filtering policy for control and escape sequences.
data SanitizePolicy
  = -- | Preserve validated SGR colour/style sequences; neutralise everything else.
    SgrOnly
  | -- | Strip even SGR sequences (for @NO_COLOR@ or non-TTY logs).
    StripAll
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
--   * Every other C0, DEL, C1 control (including U+009B CSI / U+009C ST),
--     Unicode bidi control (Trojan Source), and Format (@Cf@) character is
--     replaced with @U+FFFD@.
sanitize :: SanitizePolicy -> Text -> SafeText
sanitize pol = SafeText . T.concat . go
 where
  go t
    | T.null t = []
    | otherwise =
        let (plain, rest) = T.span isPlain t
         in plain : case T.uncons rest of
              Nothing -> []
              Just ('\ESC', r) -> case takeSgr r of
                Just (ps, r') ->
                  case pol of
                    SgrOnly -> ("\ESC[" <> ps <> "m") : go r'
                    StripAll -> go r'
                Nothing -> "^[" : go r
              Just ('\r', r) -> go r
              Just (_, r) -> "\xFFFD" : go r

  isPlain c =
    c == '\n'
      || c == '\t'
      || (not (isControl c) && not (isBidiOrFormat c))

  isBidiOrFormat c =
    generalCategory c == Format
      || (c >= '\x202A' && c <= '\x202E')
      || (c >= '\x2066' && c <= '\x2069')
      || c == '\x200E'
      || c == '\x200F'
      || c == '\x061C'

-- | Convenience alias for single-line sanitization.
sanitizeLine :: SanitizePolicy -> Text -> SafeText
sanitizeLine = sanitize

-- | Parses the tail immediately after @\\ESC@ if it is a safe visual SGR sequence.
-- Rejects dangerous/disruptive parameters such as blink (5/6), conceal (8), and
-- strikethrough (9) (R-H18).
takeSgr :: Text -> Maybe (Text, Text)
takeSgr t = do
  ('[', r) <- T.uncons t
  let (ps, r1) = T.span isSgrParam r
  if T.compareLength ps maxSgrParamsLen == GT || not (isSafeSgrParams ps)
    then Nothing
    else do
      ('m', r2) <- T.uncons r1
      pure (ps, r2)

isSgrParam :: Char -> Bool
isSgrParam c = isDigit c || c == ';' || c == ':'

isSafeSgrParams :: Text -> Bool
isSafeSgrParams ps
  | T.null ps = True
  | otherwise = goTokens (T.splitOn ";" ps)
 where
  goTokens [] = True
  goTokens (tok : rest)
    | tok `elem` ["38", "48", "58"] = case rest of
        ("2" : _r : _g : _b : more) -> goTokens more
        ("5" : _n : more) -> goTokens more
        _ -> False
    | Just (base, _sub) <- matchColon tok = base `elem` ["4", "38", "48", "58"] && goTokens rest
    | otherwise = case readMaybe (T.unpack tok) :: Maybe Int of
        Just n -> safeCode n && goTokens rest
        Nothing -> False
  matchColon tok =
    let (a, b) = T.breakOn ":" tok
     in if T.null b then Nothing else Just (a, T.drop 1 b)
  safeCode n =
    n `elem` [0, 1, 2, 3, 4, 22, 23, 24, 59]
      || (n >= 30 && n <= 39)
      || (n >= 40 && n <= 49)
      || (n >= 90 && n <= 97)
      || (n >= 100 && n <= 107)

-- | Returns 'True' iff the text following an @\\ESC@ starts with a valid SGR sequence
-- and contains no unescaped trailing control bytes before @m@.
isSgrSequence :: Text -> Bool
isSgrSequence t = case takeSgr t of
  Just _ -> True
  Nothing -> False

-- | Streaming state for chunked console forwarding so a valid SGR sequence
-- split across two read buffers is preserved rather than mangled into @^[*.
newtype SanState = SanState {ssPending :: Text}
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
