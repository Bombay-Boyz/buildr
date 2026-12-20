{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- |
-- Module      : Buildr.Event
-- Description : Event Protocol v1 specification, types, and JSON streaming codecs.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Published Event Protocol v1 specification for build front-ends and compilers.
-- Every event in the stream is a self-contained, typed record with monotonic sequence
-- numbering and nanosecond timestamps.
module Buildr.Event
  ( -- * Core Envelope & Kinds
    ProtocolVersion
  , currentProtocolVersion
  , Event (..)
  , EventSource (..)
  , ValueKind (..)
  , EventPayload (..)
    -- * Domain Payload Structures
  , PlanUnit (..)
    -- * Domain identifiers (audit R-08)
  , UnitId (..)
  , PackageName (..)
  , ModuleName (..)
  , UnitStyle (..)
  , ModuleNode (..)
  , GraphCoverage (..)
  , GraphEdge (..)
  , DiagnosticSeverity (..)
  , SourceSpan (..)
  , spanKnown
  , spanLocation
  , DiagnosticPayload (..)
  , BuildOutcome (..)
  , BuildCounts (..)
    -- * Codec and Smart Construction
  , mkEvent
  , encodeEventLine
  , decodeEventLine
    -- * Shared Stream Validator (audit F-18)
  , StreamFinality (..)
  , StreamValidationResult (..)
  , validateEventLines
  , validateEventStream
    -- * Stream Recognisers & Diagnostic Formatting (§13, §22 G4, G5)
  , ErrorStyle (..)
  , parseTimingLine
  , GhcStdoutLine (..)
  , parseGhcStdoutLine
  , DumpJoin
  , stepDumpJoin
  , flushDumpJoin
  , parseCabalLifecycleLine
  , parseGhcDiagnosticJson
  , formatDiagnostic
  , formatDiagnosticWithStyle
  ) where

import Buildr.Terminal.Sanitize (SanitizePolicy (SgrOnly), sanitize, unSafeText)
import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=), object, withObject, encode, decodeStrict)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (toList)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import GHC.Generics (Generic)
import Text.Read (readMaybe)

-- | Current protocol major version (fixed at 1 for Event Protocol v1).
type ProtocolVersion = Int

-- | Literal 1 for Protocol Version 1.
currentProtocolVersion :: ProtocolVersion
currentProtocolVersion = 1

-- | The origin subsystem that generated the event.
data EventSource
  = SrcCabal
  | SrcGhc
  | SrcPlan
  | SrcGraph
  | SrcHistory
  | SrcBuildr
  deriving stock (Eq, Show, Generic)

instance ToJSON EventSource where
  toJSON = \case
    SrcCabal   -> "cabal"
    SrcGhc     -> "ghc"
    SrcPlan    -> "plan"
    SrcGraph   -> "graph"
    SrcHistory -> "history"
    SrcBuildr  -> "buildr"

instance FromJSON EventSource where
  parseJSON = Aeson.withText "EventSource" $ \case
    "cabal"   -> pure SrcCabal
    "ghc"     -> pure SrcGhc
    "plan"    -> pure SrcPlan
    "graph"   -> pure SrcGraph
    "history" -> pure SrcHistory
    "buildr"  -> pure SrcBuildr
    "clang"   -> pure SrcGhc
    other     -> fail ("Unknown event source: " <> T.unpack other)

-- | The epistemological kind of the event payload, enforcing the Honesty Contract.
data ValueKind
  = ValueObserved  -- ^ Measured wall-clock / monotonic duration at arrival.
  | ValueReported  -- ^ Directly stated by GHC, Cabal, or compiler flags.
  | ValueDerived   -- ^ Computed solely from reported and observed facts.
  | ValueEstimate  -- ^ Predicted from history cache; never shown as fact.
  deriving stock (Eq, Show, Generic)

instance ToJSON ValueKind where
  toJSON = \case
    ValueObserved -> "observed"
    ValueReported -> "reported"
    ValueDerived  -> "derived"
    ValueEstimate -> "estimate"

instance FromJSON ValueKind where
  parseJSON = Aeson.withText "ValueKind" $ \case
    "observed" -> pure ValueObserved
    "reported" -> pure ValueReported
    "derived"  -> pure ValueDerived
    "estimate" -> pure ValueEstimate
    other      -> fail ("Unknown value kind: " <> T.unpack other)

-- | Whether a Cabal unit belongs to the local workspace or the immutable store.
data UnitStyle = StyleLocal | StyleStore deriving stock (Eq, Show, Generic)

instance ToJSON UnitStyle where
  toJSON StyleLocal = "local"
  toJSON StyleStore = "store"

instance FromJSON UnitStyle where
  parseJSON = Aeson.withText "UnitStyle" $ \case
    "local" -> pure StyleLocal
    "store" -> pure StyleStore
    other   -> fail ("Unknown unit style: " <> T.unpack other)

-- | A Cabal unit id, e.g. @demo-0.1.0.0-inplace@ (audit R-08).
--
-- The three identifier newtypes encode exactly like 'Text' on the wire, so
-- the event protocol and recorded traces are unchanged; they exist so a
-- package name can no longer be passed where a unit id or module is meant.
newtype UnitId = UnitId { unUnitId :: Text }
  deriving stock (Generic)
  deriving newtype (Eq, Ord, Show, IsString, ToJSON, FromJSON, Aeson.ToJSONKey, Aeson.FromJSONKey, Semigroup)

-- | A Cabal package name, e.g. @demo@.
newtype PackageName = PackageName { unPackageName :: Text }
  deriving stock (Generic)
  deriving newtype (Eq, Ord, Show, IsString, ToJSON, FromJSON, Aeson.ToJSONKey, Aeson.FromJSONKey, Semigroup)

-- | A Haskell module name, e.g. @Data.Map.Internal@.
newtype ModuleName = ModuleName { unModuleName :: Text }
  deriving stock (Generic)
  deriving newtype (Eq, Ord, Show, IsString, ToJSON, FromJSON, Aeson.ToJSONKey, Aeson.FromJSONKey, Semigroup)

-- | A unit planned by Cabal in plan.json.
data PlanUnit = PlanUnit
  { puId            :: !UnitId
  , puPackage       :: !PackageName
  , puVersion       :: !Text
  , puComponent     :: !Text
  , puStyle         :: !UnitStyle
  , puDependencies  :: ![UnitId]
  , puRebuildReason :: !(Maybe Text)
  } deriving stock (Eq, Show, Generic)

instance ToJSON PlanUnit
instance FromJSON PlanUnit

-- | A module within a unit's dependency graph.
data ModuleNode = ModuleNode
  { mnName       :: !ModuleName
  , mnSourcePath :: !FilePath
  , mnIsBoot     :: !Bool
  } deriving stock (Eq, Show, Generic)

-- | Wire names per docs/event-protocol-v1.md §3.3; the old generic names
-- (@mnName@, …) are still accepted.
instance ToJSON ModuleNode where
  toJSON n = object [ "name" .= mnName n, "sourcePath" .= mnSourcePath n, "isBoot" .= mnIsBoot n ]
instance FromJSON ModuleNode where
  parseJSON = withObject "ModuleNode" $ \o -> ModuleNode
    <$> (o .: "name" <|> o .: "mnName")
    <*> (o .: "sourcePath" <|> o .: "mnSourcePath")
    <*> (fromMaybe False <$> (o .:? "isBoot" >>= maybe (o .:? "mnIsBoot") (pure . Just)))

-- | A directed edge in the module dependency graph.
data GraphEdge = GraphEdge
  { geSource         :: !(Maybe ModuleName)
  , geTarget         :: !ModuleName
  , geIsSourceImport :: !Bool
  } deriving stock (Eq, Show, Generic)

instance ToJSON GraphEdge where
  toJSON e = object [ "source" .= geSource e, "target" .= geTarget e, "isSourceImport" .= geIsSourceImport e ]
instance FromJSON GraphEdge where
  parseJSON = withObject "GraphEdge" $ \o -> GraphEdge
    <$> (o .:? "source" >>= maybe (o .:? "geSource") (pure . Just))
    <*> (o .: "target" <|> o .: "geTarget")
    <*> (fromMaybe False <$> (o .:? "isSourceImport" >>= maybe (o .:? "geIsSourceImport") (pure . Just)))

-- | Source code span for diagnostics.
data SourceSpan = SourceSpan
  { spanFile   :: !FilePath
  , spanStartLine :: !Int
  , spanStartCol  :: !Int
  , spanEndLine   :: !Int
  , spanEndCol    :: !Int
  } deriving stock (Eq, Show, Generic)

instance ToJSON SourceSpan where
  toJSON sp = object [ "file" .= spanFile sp, "startLine" .= spanStartLine sp, "startCol" .= spanStartCol sp
                     , "endLine" .= spanEndLine sp, "endCol" .= spanEndCol sp ]

-- | Accepts the encoder's field names (@spanFile@, @spanStartLine@, …) and
-- the names in docs/event-protocol-v1.md §3.8 (@file@, @startLine@, …).
instance FromJSON SourceSpan where
  parseJSON = withObject "SourceSpan" $ \o -> SourceSpan
    <$> (o .: "spanFile" <|> o .: "file")
    <*> (o .: "spanStartLine" <|> o .: "startLine")
    <*> (o .: "spanStartCol" <|> o .: "startCol")
    <*> (o .: "spanEndLine" <|> o .: "endLine")
    <*> (o .: "spanEndCol" <|> o .: "endCol")

-- | Whether GHC reported where the diagnostic is (file and line).
spanKnown :: SourceSpan -> Bool
spanKnown sp = not (null (spanFile sp)) && spanStartLine sp > 0

-- | @file:line:col@, or @(no source location)@ when GHC gave none.
spanLocation :: SourceSpan -> Text
spanLocation sp
  | spanKnown sp = T.pack (spanFile sp) <> ":" <> T.pack (show (spanStartLine sp)) <> ":" <> T.pack (show (spanStartCol sp))
  | not (null (spanFile sp)) = T.pack (spanFile sp)
  | otherwise = "(no source location)"

-- | Severity classification for compiler diagnostics.
data DiagnosticSeverity = SeverityError | SeverityWarning | SeverityInfo deriving stock (Eq, Show, Generic)

instance ToJSON DiagnosticSeverity where
  toJSON = \case
    SeverityError   -> "Error"     -- spec §3.8; decoding is case-insensitive
    SeverityWarning -> "Warning"
    SeverityInfo    -> "Info"

instance FromJSON DiagnosticSeverity where
  parseJSON = Aeson.withText "DiagnosticSeverity" $ \t -> case T.toLower t of
    "error"   -> pure SeverityError
    "warning" -> pure SeverityWarning
    "info"    -> pure SeverityInfo
    other     -> fail ("Unknown severity: " <> T.unpack other)

-- | Detailed payload for GHC diagnostics parsed via JSON.
data DiagnosticPayload = DiagnosticPayload
  { diagSeverity :: !DiagnosticSeverity
  , diagCode     :: !(Maybe Int)
  , diagSpan     :: !SourceSpan
  , diagMessage  :: ![Text]
  , diagHints    :: ![Text]
  , diagFlag     :: !(Maybe Text)
  } deriving stock (Eq, Show, Generic)

instance ToJSON DiagnosticPayload where
  toJSON d = object [ "severity" .= diagSeverity d, "code" .= diagCode d, "span" .= diagSpan d
                    , "message" .= diagMessage d, "hints" .= diagHints d, "flag" .= diagFlag d ]
-- | Accepts the encoder's names (@diagSeverity@, @diagSpan@, …) and the
-- spec's (§3.8: @severity@, @code@, @span@, @message@, @hints@, @flag@).
instance FromJSON DiagnosticPayload where
  parseJSON = withObject "DiagnosticPayload" $ \o -> DiagnosticPayload
    <$> (o .: "diagSeverity" <|> o .: "severity")
    <*> (o .:? "diagCode" >>= maybe (o .:? "code") (pure . Just))
    <*> (o .: "diagSpan" <|> o .: "span")
    <*> (o .: "diagMessage" <|> o .: "message")
    <*> (fromMaybe [] <$> (o .:? "diagHints" >>= maybe (o .:? "hints") (pure . Just)))
    <*> (o .:? "diagFlag" >>= maybe (o .:? "flag") (pure . Just))

-- | Terminal outcome of a build run.
data BuildOutcome = BuildSuccess | BuildFailed | BuildCancelled deriving stock (Eq, Show, Generic)

instance ToJSON BuildOutcome where
  toJSON = \case
    BuildSuccess   -> "BuildSuccess"     -- spec §3.9
    BuildFailed    -> "BuildFailed"
    BuildCancelled -> "BuildCancelled"

instance FromJSON BuildOutcome where
  parseJSON = Aeson.withText "BuildOutcome" $ \case
    "success"        -> pure BuildSuccess
    "BuildSuccess"   -> pure BuildSuccess
    "failed"         -> pure BuildFailed
    "BuildFailed"    -> pure BuildFailed
    "cancelled"      -> pure BuildCancelled
    "BuildCancelled" -> pure BuildCancelled
    other            -> fail ("Unknown build outcome: " <> T.unpack other)

-- | Summary module counts at build completion.
data BuildCounts = BuildCounts
  { countDone       :: !Int
  , countFailed     :: !Int
  , countBlocked    :: !Int
  , countNotReached :: !Int
  , countSkipped    :: !Int
  } deriving stock (Eq, Show, Generic)

instance ToJSON BuildCounts where
  toJSON bc = object
    [ "bcDone"       .= countDone bc        -- spec §3.9
    , "bcFailed"     .= countFailed bc
    , "bcBlocked"    .= countBlocked bc
    , "bcNotReached" .= countNotReached bc
    , "bcSkipped"    .= countSkipped bc
    ]

instance FromJSON BuildCounts where
  parseJSON = withObject "BuildCounts" $ \o ->
    BuildCounts
      <$> (o .: "countDone" <|> o .: "bcDone" <|> o .: "done")
      <*> (o .: "countFailed" <|> o .: "bcFailed" <|> o .: "failed")
      <*> (o .: "countBlocked" <|> o .: "bcBlocked" <|> o .: "blocked")
      <*> (o .: "countNotReached" <|> o .: "bcNotReached" <|> o .: "notReached")
      <*> (o .: "countSkipped" <|> o .: "bcSkipped" <|> o .: "skipped")

-- | Coverage level for a module dependency graph (Protocol v1 additive field).
data GraphCoverage
  = GraphComplete
  | GraphPartial
  | GraphUnknown
  deriving stock (Eq, Show, Generic)

instance ToJSON GraphCoverage where
  toJSON = \case
    GraphComplete -> Aeson.String "complete"
    GraphPartial  -> Aeson.String "partial"
    GraphUnknown  -> Aeson.String "unknown"

instance FromJSON GraphCoverage where
  parseJSON = Aeson.withText "GraphCoverage" $ \case
    "complete" -> pure GraphComplete
    "partial"  -> pure GraphPartial
    "unknown"  -> pure GraphUnknown
    other      -> fail ("Unknown graph coverage: " <> T.unpack other)

-- | The closed set of event payload schemas supported in Protocol v1.
data EventPayload
  = PayloadBuildStarted !Text !Text !Text !Text ![Text]
    -- ^ buildr, cabal, ghc versions; optimisation profile; user's cabal flags (§3.1)
  | PayloadPlanReady ![PlanUnit]
  | PayloadGraphKnown !UnitId ![ModuleNode] ![GraphEdge]
  | PayloadUnitStarted !UnitId
  | PayloadUnitCompleted !UnitId !Int
  | PayloadUnitFailed !UnitId !Int !(Maybe FilePath)
  | PayloadUnitStopped !UnitId
  | PayloadModuleStarted !UnitId !ModuleName !Int !Int !FilePath !FilePath !(Maybe Text)
  | PayloadModulePhase !UnitId !ModuleName !Text !Int64 !Int64
  | PayloadModuleFinished !UnitId !ModuleName
  | PayloadModuleSkipped !UnitId !ModuleName !Text
  | PayloadDiagnostic !(Maybe UnitId) !DiagnosticPayload
  | PayloadOpaque !(Maybe Text) !Text ![Text] !Text
  | PayloadSlotsChanged !Int !Int
  | PayloadLinking !Text !Text
  | PayloadBuildDone !BuildOutcome !BuildCounts !Int64
  deriving stock (Eq, Show, Generic)

instance ToJSON EventPayload where
  toJSON = \case
    PayloadBuildStarted b c g prof flags -> object
      [ "kind" .= ("BuildStarted" :: Text), "buildrVersion" .= b, "cabalVersion" .= c, "ghcVersion" .= g
      , "profile" .= prof, "userFlags" .= flags ]
    PayloadPlanReady units -> object
      [ "kind" .= ("PlanReady" :: Text), "units" .= units ]
    PayloadGraphKnown u mods edges -> object
      [ "kind" .= ("GraphKnown" :: Text), "unit" .= u, "modules" .= mods, "edges" .= edges
      , "origin" .= ("source-scan" :: Text)   -- imports read from source files, not from GHC
      , "coverage" .= GraphPartial
      , "unreadableFiles" .= (0 :: Int) ]
    PayloadUnitStarted u -> object
      [ "kind" .= ("UnitStarted" :: Text), "unit" .= u ]
    PayloadUnitCompleted u code -> object
      [ "kind" .= ("UnitCompleted" :: Text), "unit" .= u, "exitCode" .= code ]
    PayloadUnitFailed u code logPath -> object
      [ "kind" .= ("UnitFailed" :: Text), "unit" .= u, "exitCode" .= code, "logPath" .= logPath ]
    PayloadUnitStopped u -> object
      [ "kind" .= ("UnitStopped" :: Text), "unit" .= u ]
    PayloadModuleStarted u m k n src obj reas -> object
      [ "kind" .= ("ModuleStarted" :: Text), "unit" .= u, "module" .= m, "k" .= k, "n" .= n
      , "sourcePath" .= src, "obj" .= obj, "reason" .= reas ]
        -- was "src", which collides with the envelope's "src" and was always lost
    PayloadModulePhase u m phase ms alloc -> object
      [ "kind" .= ("ModulePhase" :: Text), "unit" .= u, "module" .= m, "phase" .= phase
      , "ms" .= ms, "alloc" .= alloc ]
    PayloadModuleFinished u m -> object
      [ "kind" .= ("ModuleFinished" :: Text), "unit" .= u, "module" .= m ]
    PayloadModuleSkipped u m reas -> object
      [ "kind" .= ("ModuleSkipped" :: Text), "unit" .= u, "module" .= m, "reason" .= reas ]
    PayloadDiagnostic mu diag -> object
      [ "kind" .= ("Diagnostic" :: Text), "unit" .= mu, "diagnostic" .= diag ]
    PayloadOpaque mu strm lines' cls -> object
      [ "kind" .= ("Opaque" :: Text), "unit" .= mu, "stream" .= strm, "lines" .= lines', "class" .= cls ]
    PayloadSlotsChanged busy total -> object
      [ "kind" .= ("SlotsChanged" :: Text), "busy" .= busy, "total" .= total ]
    PayloadLinking u tgt -> object
      [ "kind" .= ("Linking" :: Text), "unit" .= u, "target" .= tgt ]
    PayloadBuildDone outcome counts timeNs -> object
      [ "kind" .= ("BuildDone" :: Text), "outcome" .= outcome, "counts" .= counts, "wallNs" .= timeNs ]

instance FromJSON EventPayload where
  parseJSON = withObject "EventPayload" $ \o -> do
    kind <- o .: "kind"
    case (kind :: Text) of
      "BuildStarted"   -> PayloadBuildStarted <$> (o .: "buildr" <|> o .: "buildrVersion")
                                              <*> (o .: "cabal" <|> o .: "cabalVersion")
                                              <*> (o .: "ghc" <|> o .: "ghcVersion")
                                              <*> (fromMaybe "" <$> o .:? "profile")
                                              <*> (fromMaybe [] <$> o .:? "userFlags")
      "PlanReady"      -> PayloadPlanReady <$> o .: "units"
      "GraphKnown"     -> do
        -- Validate optional additive fields (default unknown / 0 when absent).
        (_ :: Maybe GraphCoverage) <- o .:? "coverage"
        mUnred <- o .:? "unreadableFiles"
        case (mUnred :: Maybe Int) of
          Just n | n < 0 -> fail "unreadableFiles must be >= 0"
          _              -> PayloadGraphKnown <$> o .: "unit" <*> o .: "modules" <*> o .: "edges"
      "UnitStarted"    -> PayloadUnitStarted <$> o .: "unit"
      "UnitCompleted"  -> PayloadUnitCompleted <$> o .: "unit" <*> o .: "exitCode"
      "UnitFailed"     -> PayloadUnitFailed <$> o .: "unit" <*> o .: "exitCode" <*> (o .:? "logPath" >>= maybe (o .:? "log") (pure . Just))
      "UnitStopped"    -> PayloadUnitStopped <$> o .: "unit"
      "ModuleStarted"  -> PayloadModuleStarted <$> o .: "unit" <*> o .: "module" <*> o .: "k" <*> o .: "n"
                            <*> (o .: "sourcePath" <|> o .: "source" <|> o .: "srcPath" <|> pure "")
                            -- old traces: their "src" is the envelope source, not a file
                            <*> o .: "obj" <*> o .:? "reason"
      "ModulePhase"    -> PayloadModulePhase <$> o .: "unit" <*> o .: "module" <*> o .: "phase"
                            <*> o .: "ms" <*> o .: "alloc"
      "ModuleFinished" -> PayloadModuleFinished <$> o .: "unit" <*> o .: "module"
      "ModuleSkipped"  -> PayloadModuleSkipped <$> o .: "unit" <*> o .: "module" <*> o .: "reason"
      "Diagnostic"     -> PayloadDiagnostic <$> o .:? "unit" <*> (o .: "diag" <|> o .: "diagnostic")
      "Opaque"         -> PayloadOpaque <$> o .:? "unit" <*> o .: "stream" <*> o .: "lines" <*> o .: "class"
      "SlotsChanged"   -> PayloadSlotsChanged <$> (o .: "busy" <|> o .: "busySlots") <*> (o .: "total" <|> o .: "totalSlots")
      "Linking"        -> PayloadLinking <$> o .: "unit" <*> o .: "target"
      "BuildDone"      -> PayloadBuildDone <$> o .: "outcome" <*> o .: "counts" <*> (o .: "wallNs" <|> o .: "wallTimeNs")
      other            -> fail ("Unrecognised event kind: " <> T.unpack other)

-- | The canonical Event Protocol v1 envelope.
data Event = Event
  { eventVersion   :: !ProtocolVersion
  , eventSeq       :: !Int64
  , eventTimestamp :: !Int64
  , eventSource    :: !EventSource
  , eventValKind   :: !ValueKind
  , eventPayload   :: !EventPayload
  } deriving stock (Eq, Show, Generic)

instance ToJSON Event where
  toJSON ev =
    let payloadVal = toJSON (eventPayload ev)
        envelopePairs =
          [ "v"         .= eventVersion ev
          , "seq"       .= eventSeq ev
          , "t"         .= eventTimestamp ev
          , "src"       .= eventSource ev
          , "valueKind" .= eventValKind ev
          ]
    in case payloadVal of
         Aeson.Object payloadMap ->
           case object envelopePairs of
             Aeson.Object envMap -> Aeson.Object (envMap <> payloadMap)
             _                   -> payloadVal
         _ -> object envelopePairs

instance FromJSON Event where
  parseJSON = withObject "Event" $ \o -> do
    v <- o .: "v"
    seq' <- o .: "seq"
    t <- o .: "t"
    src <- o .: "src"
    vk <- o .: "valueKind"
    payload <- parseJSON (Aeson.Object o)
    pure Event
      { eventVersion   = v
      , eventSeq       = seq'
      , eventTimestamp = t
      , eventSource    = src
      , eventValKind   = vk
      , eventPayload   = payload
      }

-- | Constructs a valid Event envelope stamping Protocol Version 1.
mkEvent :: Int64 -> Int64 -> EventSource -> ValueKind -> EventPayload -> Event
mkEvent s t src vk payload = Event
  { eventVersion   = currentProtocolVersion
  , eventSeq       = s
  , eventTimestamp = t
  , eventSource    = src
  , eventValKind   = vk
  , eventPayload   = payload
  }

-- | Serializes an Event to a single JSON line without internal newlines.
encodeEventLine :: Event -> BS.ByteString
encodeEventLine ev = BSL.toStrict (encode ev) <> "\n"

-- | Deserializes a single JSON line into an Event.
decodeEventLine :: BS.ByteString -> Maybe Event
decodeEventLine = decodeStrict

parseFiniteNonNegMs :: Text -> Maybe Double
parseFiniteNonNegMs txt = do
  d <- readMaybe (T.unpack txt)
  if isNaN d || isInfinite d || d < 0.0 || d > 9.0e18
    then Nothing
    else Just d

-- | Purely parses a GHC @-ddump-timings@ line into @(phaseName, ms, allocBytes)@ (§22 G4).
-- GHC reports @time=@ in milliseconds; sub-0.5 ms phases round to @0 ms@ honestly
-- (never clamped to 1 ms), and non-finite or negative values are rejected.
parseTimingLine :: Text -> Maybe (Text, Int64, Int64)
parseTimingLine line = do
  allocTxt <- findPref "alloc="
  timeTxt  <- findPref "time="
  alloc    <- readMaybe (T.unpack allocTxt) :: Maybe Int64
  timeMsD  <- parseFiniteNonNegMs timeTxt
  guard (alloc >= 0)
  let phaseWords = takeWhile (\w -> not (T.isPrefixOf "alloc=" w)) ws
      rawPhase   = T.unwords phaseWords
      cleanPhase = T.dropWhileEnd (== ':') (fst (T.breakOn " (" (T.takeWhile (/= '[') rawPhase)))
      phaseName  = if T.null (T.strip cleanPhase) then "phase" else T.strip cleanPhase
      timeMs     = max 0 (round timeMsD :: Int64)
  pure (phaseName, timeMs, alloc)
  where
    ws = T.words line
    findPref pref = case filter (T.isPrefixOf pref) ws of
      (w:_) -> Just (T.drop (T.length pref) w)
      []    -> Nothing

-- | Classification of one line of GHC @--make@ stdout as seen by the wrapper.
data GhcStdoutLine
  = GhcCompiling !Int !Int !ModuleName !FilePath !FilePath !(Maybe Text)
    -- ^ @[k of n] Compiling M ( src, obj[, dyn_obj] ) [reason]@
  | GhcTiming !(Maybe Text) !Text !Int64 !Int64
    -- ^ @-ddump-timings@ result: module (when GHC names one), phase, ms, alloc bytes
  | GhcDumpNoise
    -- ^ other @-ddump-timings@ output (@*** Phase [M]:@ headers, garbled
    --   interleavings under @-j@); never shown to the user
  | GhcOther
    -- ^ anything else; forwarded to the user unchanged
  deriving stock (Eq, Show)

-- | Classifies a GHC stdout line. Total; unknown shapes are 'GhcOther'.
--
-- Only the wrapper's own @-ddump-timings@ output is ever swallowed: lines
-- starting with @*** @, or containing both @alloc=@ and @time=@.
parseGhcStdoutLine :: Text -> GhcStdoutLine
parseGhcStdoutLine raw
  | Just c <- compiling = c
  | "*** " `T.isPrefixOf` line = GhcDumpNoise
  | "alloc=" `T.isInfixOf` line && "time=" `T.isInfixOf` line =
      case parseTimingLine line of
        Just (phase, ms, alloc) -> GhcTiming (bracketed line) phase ms alloc
        Nothing                 -> GhcDumpNoise
  | otherwise = GhcOther
  where
    line = T.strip raw
    -- The module is the last @[...]@ before @]:@; the Simplifier's own record
    -- (@SimplMode {sm_names = [...]}@) contains brackets too.
    bracketed l =
      let (beforeColon, rest) = T.breakOn "]:" l
          m = T.takeWhileEnd (/= '[') beforeColon
      in if T.null rest || T.null m || T.any (== ' ') m || m == beforeColon then Nothing else Just m
    compiling = do
      rest0 <- T.stripPrefix "[" line
      let (kTxt, rest1) = T.breakOn " of " rest0
      rest2 <- T.stripPrefix " of " rest1
      let (nTxt, rest3) = T.breakOn "]" rest2
      rest4 <- T.stripPrefix "]" rest3
      k <- readMaybe (T.unpack (T.strip kTxt))
      n <- readMaybe (T.unpack (T.strip nTxt))
      rest5 <- T.stripPrefix "Compiling " (T.stripStart rest4)
      let (modTxt, rest6) = T.breakOn "(" rest5
          modName = T.strip modTxt
          (inside, rest7) = T.breakOn ")" (T.drop 1 rest6)
          parts = map T.strip (T.splitOn "," inside)
          reason = let r0 = T.strip (T.drop 1 rest7)
                   in if T.null r0 then Nothing else Just (T.dropAround (`elem` ['[', ']']) r0)
      if T.null modName || T.any (== ' ') modName then Nothing else
        case parts of
          (src : obj : _) -> Just (GhcCompiling k n (ModuleName modName) (T.unpack src) (T.unpack obj) reason)
          [src]           -> Just (GhcCompiling k n (ModuleName modName) (T.unpack src) "" reason)
          []              -> Just (GhcCompiling k n (ModuleName modName) "" "" reason)

-- | Pending multi-line dump entry and its open-bracket depth.
type DumpJoin = Maybe (Text, Int)

-- | Joins GHC dump entries that span several lines. Under @-ddump-timings@
-- the Simplifier prints @Simplifier (SimplMode {...,@ and continues the record
-- on following lines until the brackets close (@...}) [M]: alloc=… time=…@).
-- Only lines that /start/ a dump entry (@*** @ or @Simplifier@) can open a
-- join, so ordinary output is never held back. Returns the next state and,
-- when an entry is complete, the whole entry as one line.
stepDumpJoin :: DumpJoin -> Text -> (DumpJoin, Maybe Text)
stepDumpJoin pending line = case pending of
  Just (acc, depth) ->
    let acc' = acc <> " " <> T.strip line
        depth' = depth + bracketDelta line
    in if depth' <= 0 then (Nothing, Just acc') else (Just (acc', depth'), Nothing)
  Nothing
    | startsDump && d > 0 -> (Just (T.stripEnd line, d), Nothing)
    | otherwise           -> (Nothing, Just line)
  where
    d = bracketDelta line
    l = T.stripStart line
    startsDump = "*** " `T.isPrefixOf` l || "Simplifier" `T.isPrefixOf` l

-- | At end of stream: an unfinished entry is released as-is.
flushDumpJoin :: DumpJoin -> Maybe Text
flushDumpJoin = fmap fst

bracketDelta :: Text -> Int
bracketDelta = T.foldl' (\n c -> n + open c - close c) 0
  where
    open c  = if c `elem` ("([{" :: String) then 1 else 0
    close c = if c `elem` (")]}" :: String) then 1 else 0

-- | Purely parses Cabal stdout lifecycle lines to detect unit progress (§22 G5).
parseCabalLifecycleLine :: Text -> Maybe EventPayload
parseCabalLifecycleLine rawLine =
  let line = T.strip rawLine
      ws = T.words line
  in case ws of
       ("Starting" : pkg : _) ->
         Just (PayloadUnitStarted (cleanPkg pkg))
       ("Building" : "library" : "for" : pkg : _) ->
         Just (PayloadUnitStarted (cleanPkg pkg))
       ("Building" : "executable" : _exe : "for" : pkg : _) ->
         Just (PayloadUnitStarted (cleanPkg pkg))
       ("Building" : "test" : "suite" : _tst : "for" : pkg : _) ->
         Just (PayloadUnitStarted (cleanPkg pkg))
       ("Building" : pkg : _) ->
         Just (PayloadUnitStarted (cleanPkg pkg))
       ("Installing" : pkg : _) ->
         Just (PayloadUnitCompleted (cleanPkg pkg) 0)
       ("Completed" : pkg : _) ->
         Just (PayloadUnitCompleted (cleanPkg pkg) 0)
       ("Failed" : "to" : "build" : pkg : rest) ->
         Just (PayloadUnitFailed (cleanPkg pkg) 1 (extractLogPath rest))
       ("cabal:" : "Failed" : "to" : "build" : pkg : rest) ->
         Just (PayloadUnitFailed (cleanPkg pkg) 1 (extractLogPath rest))
       ("cabal:" : "Failed" : pkg : rest) ->
         Just (PayloadUnitFailed (cleanPkg pkg) 1 (extractLogPath rest))
       ("Failed" : pkg : rest) ->
         Just (PayloadUnitFailed (cleanPkg pkg) 1 (extractLogPath rest))
       _ -> Nothing
  where
    -- Cabal prints a package-version (`demo-0.1.0.0`), a unit reference the
    -- model resolves to a unit id (see 'Buildr.Model.updateUnitByPkgOrId').
    cleanPkg p = UnitId (T.dropWhileEnd (== '.') (T.takeWhile (/= '(') p))
    extractLogPath tokens =
      case dropWhile (/= "See") tokens of
        ("See" : path : _) ->
          let p = T.dropAround (`elem` ("'\"`.,()" :: String)) path
          in if T.null p then Nothing else Just (T.unpack p)
        _ -> Nothing

-- | Intermediate representation for point coordinates in GHC JSON diagnostics.
data RawGhcPoint = RawGhcPoint
  { rgpLine   :: !(Maybe Int)
  , rgpColumn :: !(Maybe Int)
  } deriving stock (Eq, Show, Generic)

instance FromJSON RawGhcPoint where
  parseJSON = withObject "RawGhcPoint" $ \o ->
    RawGhcPoint <$> o .:? "line" <*> o .:? "column"

-- | Intermediate representation for source spans in GHC JSON diagnostics.
data RawGhcSpan = RawGhcSpan
  { rgsFile  :: !(Maybe FilePath)
  , rgsStart :: !(Maybe RawGhcPoint)
  , rgsEnd   :: !(Maybe RawGhcPoint)
  } deriving stock (Eq, Show, Generic)

instance FromJSON RawGhcSpan where
  parseJSON = withObject "RawGhcSpan" $ \o ->
    RawGhcSpan <$> o .:? "file" <*> o .:? "start" <*> o .:? "end"

-- | Raw GHC compiler diagnostic payload emitted under @-fdiagnostics-as-json@.
data RawGhcDiagnostic = RawGhcDiagnostic
  { rgdSeverity :: !DiagnosticSeverity
  , rgdCode     :: !(Maybe Int)
  , rgdSpan     :: !(Maybe RawGhcSpan)
  , rgdMessage  :: ![Text]
  , rgdHints    :: !(Maybe [Text])
  , rgdFlag     :: !(Maybe Text)
  } deriving stock (Eq, Show, Generic)

instance FromJSON RawGhcDiagnostic where
  parseJSON = withObject "RawGhcDiagnostic" $ \o -> do
    sev <- o .: "severity"
    code <- o .:? "code"
    mSpan <- o .:? "span"
    msgVal <- o .: "message"
    msgs <- case msgVal of
      Aeson.Array arr -> mapM parseJSON (toList arr)
      Aeson.String s  -> pure [s]
      _               -> fail "Expected string or array of strings for RawGhcDiagnostic message"
    mHints <- o .:? "hints"
    mFlag <- o .:? "flag"
    pure RawGhcDiagnostic
      { rgdSeverity = sev
      , rgdCode     = code
      , rgdSpan     = mSpan
      , rgdMessage  = msgs
      , rgdHints    = mHints
      , rgdFlag     = mFlag
      }

-- | Purely translates a raw GHC JSON diagnostic into the canonical domain 'DiagnosticPayload'.
rawGhcToPayload :: RawGhcDiagnostic -> DiagnosticPayload
rawGhcToPayload raw =
  let (f, sLine, sCol, eLine, eCol) = case rgdSpan raw of
        -- GHC sends no span for some diagnostics (e.g. GHC-32850). Nothing is
        -- invented: file "" and line/col 0 mean "no location" ('spanKnown').
        Nothing -> ("", 0, 0, 0, 0)
        Just sp ->
          let file = fromMaybe "" (rgsFile sp)
              (sl, sc) = case rgsStart sp of
                Just pt -> (fromMaybe 0 (rgpLine pt), fromMaybe 0 (rgpColumn pt))
                Nothing -> (0, 0)
              (el, ec) = case rgsEnd sp of
                Just pt -> (fromMaybe sl (rgpLine pt), fromMaybe sc (rgpColumn pt))
                Nothing -> (sl, sc)
          in (file, sl, sc, el, ec)
      hints = fromMaybe [] (rgdHints raw)
  in DiagnosticPayload
       { diagSeverity = rgdSeverity raw
       , diagCode     = rgdCode raw
       , diagSpan     = SourceSpan f sLine sCol eLine eCol
       , diagMessage  = rgdMessage raw
       , diagHints    = hints
       , diagFlag     = rgdFlag raw
       }

-- | Purely parses a raw GHC JSON diagnostic line emitted under @-fdiagnostics-as-json@ (§13, §22).
-- Accepts both official GHC 9.10 JSON format and buildr's internal 'DiagnosticPayload' JSON.
parseGhcDiagnosticJson :: Text -> Maybe DiagnosticPayload
parseGhcDiagnosticJson txt =
  let bs = TE.encodeUtf8 (T.strip txt)
  in case decodeStrict bs :: Maybe DiagnosticPayload of
       Just dp -> Just dp
       Nothing -> case decodeStrict bs :: Maybe RawGhcDiagnostic of
         Just raw -> Just (rawGhcToPayload raw)
         Nothing  -> Nothing

-- | Decodes and strictly validates an Event Protocol v1 JSONL stream (audit F-18).
data StreamFinality
  = StreamComplete
  | StreamIncomplete !Text
  deriving stock (Eq, Show)

data StreamValidationResult = StreamValidationResult
  { svrAcceptedEvents :: ![Event]   -- ^ accepted for model reduction (excludes trailing events after BuildDone)
  , svrAllEvents      :: ![Event]   -- ^ all decoded events (including trailing events)
  , svrAnomalies      :: ![Text]    -- ^ protocol anomaly messages
  , svrFinality       :: !StreamFinality
  , svrSkippedUnknown :: !Int       -- ^ unknown event kinds ignored for forward compatibility
  , svrMalformedCount :: !Int       -- ^ unparseable lines
  } deriving stock (Eq, Show)

knownEventKinds :: [Text]
knownEventKinds =
  [ "BuildStarted", "PlanReady", "GraphKnown", "UnitStarted", "UnitCompleted"
  , "UnitFailed", "UnitStopped", "ModuleStarted", "ModulePhase", "ModuleFinished"
  , "ModuleSkipped", "Diagnostic", "Opaque", "SlotsChanged", "Linking", "BuildDone"
  ]

isWorkPayload :: EventPayload -> Bool
isWorkPayload = \case
  PayloadBuildStarted {} -> False
  PayloadSlotsChanged {} -> False
  _                      -> True

-- | Strictly validates raw JSONL lines against Protocol v1 rules:
-- @v == 1@, strictly increasing @seq > 0@, non-negative non-decreasing @t@,
-- @BuildStarted@ at most once before work, @BuildDone@ at most once and terminal
-- (trailing events kept in 'svrAllEvents', excluded from 'svrAcceptedEvents'),
-- unknown kinds skipped with anomaly, malformed JSON marks stream 'StreamIncomplete'.
validateEventLines :: [BS.ByteString] -> StreamValidationResult
validateEventLines rawLines =
  let (acc, allEvs, anoms, malformed, unk, _pSeq, _pT, _sawStart, _sawWork, _sawDone) =
        foldl' step ([], [], [], 0 :: Int, 0 :: Int, Nothing :: Maybe Int64, Nothing :: Maybe Int64, False, False, False) (zip [1 :: Int ..] rawLines)
      finality
        | malformed > 0 = StreamIncomplete ("stream contains " <> T.pack (show malformed) <> " malformed JSON line(s)")
        | otherwise     = StreamComplete
  in StreamValidationResult (reverse acc) (reverse allEvs) (reverse anoms) finality unk malformed
  where
    step st@(acc, allEvs, anoms, mal, unk, pSeq, pT, sawStart, sawWork, sawDone) (lineNo, bs)
      | BS.all (\w -> w == 32 || w == 9 || w == 13 || w == 10) bs = st
      | otherwise =
          case decodeStrict bs :: Maybe Aeson.Value of
            Nothing ->
              (acc, allEvs, ("line " <> showT lineNo <> ": malformed JSON") : anoms, mal + 1, unk, pSeq, pT, sawStart, sawWork, sawDone)
            Just val ->
              case decodeStrict bs :: Maybe Event of
                Just ev ->
                  acceptEvent st lineNo ev
                Nothing ->
                  case extractKind val of
                    Just k | k `notElem` knownEventKinds ->
                      (acc, allEvs, ("line " <> showT lineNo <> ": unknown event kind '" <> k <> "' ignored") : anoms, mal, unk + 1, pSeq, pT, sawStart, sawWork, sawDone)
                    _ ->
                      (acc, allEvs, ("line " <> showT lineNo <> ": invalid Event Protocol v1 record") : anoms, mal + 1, unk, pSeq, pT, sawStart, sawWork, sawDone)
    extractKind (Aeson.Object o) =
      case Aeson.fromJSON (fromMaybe Aeson.Null (lookupKind o)) of
        Aeson.Success (k :: Text) -> Just k
        Aeson.Error _             -> Nothing
    extractKind _ = Nothing
    lookupKind o = case Aeson.fromJSON (Aeson.Object o) :: Aeson.Result (Map.Map Text Aeson.Value) of
      Aeson.Success m -> Map.lookup "kind" m
      Aeson.Error _   -> Nothing
    acceptEvent (acc, allEvs, anoms, mal, unk, pSeq, pT, sawStart, sawWork, sawDone) lineNo ev =
      let vOk = eventVersion ev == currentProtocolVersion
          s = eventSeq ev
          t = eventTimestamp ev
          sOk = s > 0 && maybe True (s >) pSeq
          tOk = t >= 0 && maybe True (t >=) pT
          anoms1 =
            [ "line " <> showT lineNo <> ": unsupported protocol version " <> showT (eventVersion ev) | not vOk ]
            <> [ "line " <> showT lineNo <> ": non-monotonic or invalid seq " <> showT s | not sOk ]
            <> [ "line " <> showT lineNo <> ": negative or regressing timestamp " <> showT t | not tOk ]
          (pAnoms, sawStart', sawWork', sawDone', include) = case eventPayload ev of
            PayloadBuildStarted {}
              | sawDone  -> (["line " <> showT lineNo <> ": trailing BuildStarted after BuildDone"], sawStart, sawWork, sawDone, False)
              | sawStart -> (["line " <> showT lineNo <> ": duplicate BuildStarted"], True, sawWork, sawDone, False)
              | sawWork  -> (["line " <> showT lineNo <> ": BuildStarted after work event"], True, True, sawDone, False)
              | otherwise -> ([], True, sawWork, sawDone, vOk && sOk && tOk)
            PayloadBuildDone {}
              | sawDone  -> (["line " <> showT lineNo <> ": duplicate BuildDone"], sawStart, sawWork, True, False)
              | otherwise -> ([], sawStart, True, True, vOk && sOk && tOk)
            pl
              | sawDone  -> (["line " <> showT lineNo <> ": trailing event after BuildDone"], sawStart, sawWork, True, False)
              | otherwise -> ([], sawStart, sawWork || isWorkPayload pl, sawDone, vOk && sOk && tOk)
          nextAcc = if include then ev : acc else acc
          nextSeq = if sOk then Just s else pSeq
          nextT   = if tOk then Just t else pT
      in (nextAcc, ev : allEvs, reverse (anoms1 <> pAnoms) <> anoms, mal, unk, nextSeq, nextT, sawStart', sawWork', sawDone')
    showT :: Show a => a -> Text
    showT = T.pack . show

-- | Validates an already-decoded list of events using the same Protocol v1 rules.
validateEventStream :: [Event] -> StreamValidationResult
validateEventStream = validateEventLines . map encodeEventLine

-- | Diagnostic layout formatting style (§13, §18).
data ErrorStyle
  = ErrorClassic
  | ErrorFriendly
  deriving stock (Eq, Show, Generic)

instance FromJSON ErrorStyle
instance ToJSON ErrorStyle

-- | Formats a GHC diagnostic according to Visual Grammar v1 and §13 using classic style:
-- Header with clickable location, severity, error code, warning flag, verbatim message lines, and derived doc links.
formatDiagnostic :: DiagnosticPayload -> Text
formatDiagnostic = formatDiagnosticWithStyle ErrorClassic

-- | Formats a GHC diagnostic using the requested 'ErrorStyle' (§13, §18).
-- The friendly layout rearranges GHC's fields with clear sectioning without ever rewording message content.
formatDiagnosticWithStyle :: ErrorStyle -> DiagnosticPayload -> Text
formatDiagnosticWithStyle ErrorClassic diag =
  let san = unSafeText . sanitize SgrOnly
      span' = diagSpan diag
      loc = san (spanLocation span')
      sevStr = case diagSeverity diag of
        SeverityError   -> "error"
        SeverityWarning -> "warning"
        SeverityInfo    -> "info"
      codeStr = case diagCode diag of
        Just c  -> " [GHC-" <> T.pack (show c) <> "]"
        Nothing -> ""
      flagStr = case diagFlag diag of
        Just f  -> " [" <> san f <> "]"
        Nothing -> ""
      header = loc <> ": " <> sevStr <> ":" <> codeStr <> flagStr
      msgLines = map (("    " <>) . san) (diagMessage diag)
      hintLines = map (\h -> "    • Help: " <> san h) (diagHints diag)
      docLine = case diagCode diag of
        Just c  -> ["    • Documentation: https://errors.haskell.org/messages/GHC-" <> T.pack (show c) <> " (derived)"]
        Nothing -> []
  in T.unlines ([header] <> msgLines <> hintLines <> docLine)
formatDiagnosticWithStyle ErrorFriendly diag =
  let san = unSafeText . sanitize SgrOnly
      span' = diagSpan diag
      sevStr = case diagSeverity diag of
        SeverityError   -> "ERROR"
        SeverityWarning -> "WARNING"
        SeverityInfo    -> "INFO"
      codeStr = case diagCode diag of
        Just c  -> " [GHC-" <> T.pack (show c) <> "]"
        Nothing -> ""
      flagStr = case diagFlag diag of
        Just f  -> " [" <> san f <> "]"
        Nothing -> ""
      header = "┌─ " <> sevStr <> codeStr <> flagStr <> "\n"
            <> "│  Location: " <> san (spanLocation span') <> "\n"
            <> "│"
      msgLines = map (("│  " <>) . san) (diagMessage diag)
      hintLines = if null (diagHints diag)
                    then []
                    else "│" : map (\h -> "│  • Suggestion: " <> san h) (diagHints diag)
      docLine = case diagCode diag of
        Just c  -> ["│  • Error docs: https://errors.haskell.org/messages/GHC-" <> T.pack (show c) <> " (derived)"]
        Nothing -> []
      footer = "└─────────────────────────────────────────────────────────────"
  in T.unlines ([header] <> msgLines <> hintLines <> docLine <> [footer])
