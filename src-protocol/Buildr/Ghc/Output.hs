-- |
-- Module      : Buildr.Ghc.Output
-- Description : Single typed boundary for GHC stdout/stderr/JSON output classification (audit §10.4).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Funnels every line emitted by GHC (@--make@, @-ddump-timings@, and
-- @-fdiagnostics-as-json@) through one pure, total classifier so downstream
-- code never interprets raw compiler text and unrecognised diagnostic/timing
-- shapes are counted explicitly rather than silently dropped.
module Buildr.Ghc.Output
  ( GhcOutputStream (..)
  , UnrecognisedKind (..)
  , unrecognisedClassTag
  , GhcOutput (..)
  , GhcOutputAnomalies (..)
  , totalOutputAnomalies
  , recordOutputAnomaly
  , classifyGhcLine
  , classifyCabalLine
  ) where

import Buildr.Event.GhcParse
  ( GhcStdoutLine (..)
  , parseCabalLifecycleLine
  , parseGhcDiagnosticJson
  , parseGhcStdoutLine
  )
import Buildr.Event.Protocol (DiagnosticPayload, EventPayload, ModuleName)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as T

-- | Which output stream a GHC line arrived on.
data GhcOutputStream
  = GhcStreamStdout
  | GhcStreamStderr
  deriving stock (Eq, Ord, Show)

-- | Categories of structured compiler output that failed to parse as expected.
-- Ordinary compiler prose (such as @Linking ...@) is 'OutProse', not an anomaly.
data UnrecognisedKind
  = -- | A stderr line shaped like a JSON object that did not decode as a diagnostic.
    UnrecJsonDiagnostic
  | -- | A line carrying @alloc=@ and @time=@ tokens that failed numeric parsing.
    UnrecTimingLine
  deriving stock (Eq, Ord, Show)

-- | Wire-format @Opaque.class@ tag for an 'UnrecognisedKind'.
unrecognisedClassTag :: UnrecognisedKind -> Text
unrecognisedClassTag = \case
  UnrecJsonDiagnostic -> "unrecognised-json"
  UnrecTimingLine -> "unrecognised-timing"

-- | Closed classification of one GHC output line.
data GhcOutput
  = OutCompiling !Int !Int !ModuleName !FilePath !FilePath !(Maybe Text)
  | OutTiming !(Maybe Text) !Text !Int64 !Int64
  | OutDiagnostic !DiagnosticPayload
  | OutDumpNoise
  | OutUnrecognised !UnrecognisedKind !Text
  | OutProse !Text
  deriving stock (Eq, Show)

-- | Running anomaly counters accumulated across a GHC invocation.
data GhcOutputAnomalies = GhcOutputAnomalies
  { goaUnrecJson :: !Int
  , goaUnrecTiming :: !Int
  }
  deriving stock (Eq, Show)

instance Semigroup GhcOutputAnomalies where
  a <> b =
    GhcOutputAnomalies
      { goaUnrecJson = goaUnrecJson a + goaUnrecJson b
      , goaUnrecTiming = goaUnrecTiming a + goaUnrecTiming b
      }

instance Monoid GhcOutputAnomalies where
  mempty = GhcOutputAnomalies 0 0

-- | Total unrecognised structured compiler outputs counted.
totalOutputAnomalies :: GhcOutputAnomalies -> Int
totalOutputAnomalies a = goaUnrecJson a + goaUnrecTiming a

-- | Records an 'OutUnrecognised' event into 'GhcOutputAnomalies'.
recordOutputAnomaly :: UnrecognisedKind -> GhcOutputAnomalies -> GhcOutputAnomalies
recordOutputAnomaly kind a = case kind of
  UnrecJsonDiagnostic -> a{goaUnrecJson = goaUnrecJson a + 1}
  UnrecTimingLine -> a{goaUnrecTiming = goaUnrecTiming a + 1}

-- | True when a stripped stderr line looks like a JSON diagnostic envelope.
looksLikeJsonObject :: Text -> Bool
looksLikeJsonObject line =
  T.isPrefixOf "{" line
    && any (`T.isInfixOf` line) ["\"severity\"", "\"message\"", "\"span\"", "\"code\"", "\"reason\""]

-- | Classifies one line of GHC output (total; never throws).
classifyGhcLine :: GhcOutputStream -> Text -> GhcOutput
classifyGhcLine stream raw =
  let line = T.strip raw
   in case stream of
        GhcStreamStderr ->
          case parseGhcDiagnosticJson line of
            Just diag -> OutDiagnostic diag
            Nothing
              | looksLikeJsonObject line -> OutUnrecognised UnrecJsonDiagnostic raw
              | "alloc=" `T.isInfixOf` line && "time=" `T.isInfixOf` line ->
                  case parseGhcStdoutLine line of
                    GhcTiming mMod phase ms alloc -> OutTiming mMod phase ms alloc
                    _ -> OutUnrecognised UnrecTimingLine raw
              | "*** " `T.isPrefixOf` line -> OutDumpNoise
              | otherwise -> OutProse raw
        GhcStreamStdout ->
          case parseGhcStdoutLine line of
            GhcCompiling k n m src obj reason -> OutCompiling k n m src obj reason
            GhcTiming mMod phase ms alloc -> OutTiming mMod phase ms alloc
            GhcDumpNoise
              | "alloc=" `T.isInfixOf` line && "time=" `T.isInfixOf` line ->
                  OutUnrecognised UnrecTimingLine raw
              | otherwise -> OutDumpNoise
            GhcOther -> OutProse raw

-- | Classifies one line of Cabal stdout through the same protocol boundary.
classifyCabalLine :: Text -> Maybe EventPayload
classifyCabalLine = parseCabalLifecycleLine
