{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- |
-- Module      : Buildr.Event.Protocol
-- Description : Event Protocol v1 wire types, JSON codecs, and envelope constructors.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Event.Protocol
  ( ProtocolVersion
  , currentProtocolVersion
  , Event (..)
  , EventSource (..)
  , ValueKind (..)
  , EventPayload (..)
  , PlanUnit (..)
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
  , ErrorStyle (..)
  , mkEvent
  , encodeEventLine
  , decodeEventLine
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), ToJSON (..), (.:), (.:?), (.=), object, withObject, encode, decodeStrict)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.String (IsString)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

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


-- | Diagnostic layout formatting style (§13, §18).
data ErrorStyle
  = ErrorClassic
  | ErrorFriendly
  deriving stock (Eq, Show, Generic)

instance FromJSON ErrorStyle
instance ToJSON ErrorStyle
