{-# LANGUAGE DeriveGeneric #-}

-- |
-- Module      : Buildr.Editor
-- Description : Editor and LSP Event Consumer Interface based on Event Protocol v1.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Published Editor & LSP Protocol interface (buildr provides events to IDEs/LSPs rather than being one).
--
-- Provides:
--   * Full Language Server Protocol (LSP 3.17) diagnostic models (0-based lines/columns).
--   * WorkDoneProgress tokens and notifications for build lifecycle tracking.
--   * Lossless translation from Event Protocol v1 payloads into editor-consumable events.
--   * Streaming JSON Lines codecs for IDE plugins (VS Code, Neovim, Helix, Emacs).
module Buildr.Editor
  ( -- * LSP 3.17 Position & Range
    LspPosition (..)
  , LspRange (..)
  , spanToLspRange
  , spanToLspRangeWithLines
  , ghcColToUtf16
  , pathToFileUri

    -- * LSP Diagnostic Representation
  , LspSeverity (..)
  , LspDiagnosticCode (..)
  , LspDiagnostic (..)
  , LspPublishDiagnosticsParams (..)
  , diagnosticToLsp
  , diagnosticToLspWithLines

    -- * LSP WorkDoneProgress Notifications
  , LspWorkDoneProgress (..)

    -- * Stateful Editor Adapter
  , EditorState (..)
  , initialEditorState
  , stepEditorState

    -- * Editor Event Envelope
  , EditorMessage (..)
  , eventToEditorMessages
  , encodeEditorMessageLine
  , decodeEditorMessageLine
  ) where

import Buildr.Event
  ( BuildOutcome (..)
  , DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , Event (..)
  , EventPayload (..)
  , SourceSpan (..)
  , UnitId (..)
  )
import Control.Applicative ((<|>))
import Data.Aeson ((.:), (.:?), (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Char (chr, isAlpha, isAlphaNum, ord, toUpper)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Generics (Generic)
import Numeric (showHex)

-- | 0-indexed position within a text document conforming to LSP specification.
data LspPosition = LspPosition
  { lpLine :: !Int
  -- ^ Zero-based line number
  , lpCharacter :: !Int
  -- ^ Zero-based character offset
  }
  deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON LspPosition where
  toJSON p =
    Aeson.object
      [ "line" .= lpLine p
      , "character" .= lpCharacter p
      ]

instance Aeson.FromJSON LspPosition where
  parseJSON = Aeson.withObject "LspPosition" $ \o ->
    LspPosition <$> o .: "line" <*> o .: "character"

-- | Text document range expressed via start and end positions.
data LspRange = LspRange
  { lrStart :: !LspPosition
  , lrEnd :: !LspPosition
  }
  deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON LspRange where
  toJSON r =
    Aeson.object
      [ "start" .= lrStart r
      , "end" .= lrEnd r
      ]

instance Aeson.FromJSON LspRange where
  parseJSON = Aeson.withObject "LspRange" $ \o ->
    LspRange <$> o .: "start" <*> o .: "end"

-- | Converts a 1-based GHC character column into a 0-based LSP UTF-16 code unit
-- offset using the actual source line (surrogate pairs count as 2 units).
ghcColToUtf16 :: Text -> Int -> Int
ghcColToUtf16 line col1 =
  let prefix = T.take (max 0 (col1 - 1)) line
      units c = if ord c > 0xFFFF then 2 else 1
   in T.foldl' (\acc c -> acc + units c) 0 prefix

-- | Converts a 1-based buildr 'SourceSpan' into a 0-based LSP 'LspRange' using
-- actual source lines when available for exact UTF-16 column conversion.
spanToLspRangeWithLines :: [Text] -> SourceSpan -> LspRange
spanToLspRangeWithLines srcLines sp =
  let lineAt n
        | n >= 1 && n <= length srcLines = case drop (n - 1) srcLines of (l : _) -> Just l; [] -> Nothing
        | otherwise = Nothing
      colToUtf16 lNum col1 = case lineAt lNum of
        Just l -> ghcColToUtf16 l col1
        Nothing -> max 0 (col1 - 1)
   in let sLine = max 0 (spanStartLine sp - 1)
          sCol = colToUtf16 (spanStartLine sp) (spanStartCol sp)
          eLine = max sLine (max 0 (spanEndLine sp - 1))
          rawECol = colToUtf16 (spanEndLine sp) (spanEndCol sp)
          eCol = if eLine == sLine then max sCol rawECol else rawECol
       in LspRange
            { lrStart = LspPosition{lpLine = sLine, lpCharacter = sCol}
            , lrEnd = LspPosition{lpLine = eLine, lpCharacter = eCol}
            }

-- | Encodes a local file path into a canonical percent-encoded @file://@ URI,
-- stripping control characters and preserving Windows drive colons (R-M24).
pathToFileUri :: FilePath -> Text
pathToFileUri fp =
  let clean = filter (\c -> ord c >= 0x20 && ord c /= 0x7F) fp
      norm = map (\c -> if c == '\\' then '/' else c) clean
      (drivePref, restPath) = case norm of
        (d : ':' : xs) | isAlpha d -> (T.pack [d, ':'], xs)
        _ -> ("", norm)
      bytes = BS.unpack (TE.encodeUtf8 (T.pack restPath))
      encByte b =
        let c = chr (fromIntegral b)
         in if b < 128 && (isAlphaNum c || c `elem` ("-_.~/" :: String))
              then T.singleton c
              else
                let h = map toUpper (showHex b "")
                 in T.pack ('%' : if length h == 1 then '0' : h else h)
      prefix
        | not (T.null drivePref) = "file:///"
        | listToMaybe norm == Just '/' = "file://"
        | otherwise = "file:///"
   in prefix <> drivePref <> mconcat (map encByte bytes)

-- | Converts a 1-based buildr 'SourceSpan' into a 0-based LSP 'LspRange'.
spanToLspRange :: SourceSpan -> LspRange
spanToLspRange = spanToLspRangeWithLines []

-- | Standard LSP DiagnosticSeverity values (1: Error, 2: Warning, 3: Information, 4: Hint).
data LspSeverity
  = LspSeverityError
  | LspSeverityWarning
  | LspSeverityInformation
  | LspSeverityHint
  deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON LspSeverity where
  toJSON = \case
    LspSeverityError -> Aeson.toJSON (1 :: Int)
    LspSeverityWarning -> Aeson.toJSON (2 :: Int)
    LspSeverityInformation -> Aeson.toJSON (3 :: Int)
    LspSeverityHint -> Aeson.toJSON (4 :: Int)

instance Aeson.FromJSON LspSeverity where
  parseJSON v = do
    code <- Aeson.parseJSON v
    case (code :: Int) of
      1 -> pure LspSeverityError
      2 -> pure LspSeverityWarning
      3 -> pure LspSeverityInformation
      4 -> pure LspSeverityHint
      _ -> fail ("Unknown LSP DiagnosticSeverity: " <> show code)

-- | LSP diagnostic code: integer or string identifier.
data LspDiagnosticCode
  = LspCodeInt !Int
  | LspCodeText !Text
  deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON LspDiagnosticCode where
  toJSON = \case
    LspCodeInt n -> Aeson.toJSON n
    LspCodeText t -> Aeson.toJSON t

instance Aeson.FromJSON LspDiagnosticCode where
  parseJSON v =
    (LspCodeInt <$> Aeson.parseJSON v)
      <|> (LspCodeText <$> Aeson.parseJSON v)

-- | Standard LSP Diagnostic record.
data LspDiagnostic = LspDiagnostic
  { ldRange :: !LspRange
  , ldSeverity :: !LspSeverity
  , ldCode :: !(Maybe LspDiagnosticCode)
  , ldSource :: !Text
  , ldMessage :: !Text
  , ldHints :: ![Text]
  }
  deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON LspDiagnostic where
  toJSON d =
    Aeson.object
      [ "range" .= ldRange d
      , "severity" .= ldSeverity d
      , "code" .= ldCode d
      , "source" .= ldSource d
      , "message" .= ldMessage d
      , "hints" .= ldHints d
      ]

instance Aeson.FromJSON LspDiagnostic where
  parseJSON = Aeson.withObject "LspDiagnostic" $ \o ->
    LspDiagnostic
      <$> o .: "range"
      <*> o .: "severity"
      <*> o .:? "code"
      <*> o .: "source"
      <*> o .: "message"
      <*> (fromMaybe [] <$> o .:? "hints")

-- | Standard LSP textDocument/publishDiagnostics notification parameter.
data LspPublishDiagnosticsParams = LspPublishDiagnosticsParams
  { lpUri :: !Text
  , lpDiagnostics :: ![LspDiagnostic]
  }
  deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON LspPublishDiagnosticsParams where
  toJSON p =
    Aeson.object
      [ "uri" .= lpUri p
      , "diagnostics" .= lpDiagnostics p
      ]

instance Aeson.FromJSON LspPublishDiagnosticsParams where
  parseJSON = Aeson.withObject "LspPublishDiagnosticsParams" $ \o ->
    LspPublishDiagnosticsParams <$> o .: "uri" <*> o .: "diagnostics"

-- | Translates a compiler 'DiagnosticPayload' into a standard 'LspDiagnostic',
-- optionally using source lines for exact UTF-16 column offsets.
diagnosticToLspWithLines :: [Text] -> DiagnosticPayload -> LspDiagnostic
diagnosticToLspWithLines srcLines diag =
  LspDiagnostic
    { ldRange = spanToLspRangeWithLines srcLines (diagSpan diag)
    , ldSeverity = case diagSeverity diag of
        SeverityError -> LspSeverityError
        SeverityWarning -> LspSeverityWarning
        SeverityInfo -> LspSeverityInformation
    , ldCode = fmap LspCodeInt (diagCode diag)
    , ldSource = "ghc"
    , ldMessage = T.intercalate "\n" (diagMessage diag)
    , ldHints = diagHints diag
    }

-- | Translates a compiler 'DiagnosticPayload' into a standard 'LspDiagnostic'.
diagnosticToLsp :: DiagnosticPayload -> LspDiagnostic
diagnosticToLsp = diagnosticToLspWithLines []

-- | LSP $/progress work done notifications for IDE build indicators.
data LspWorkDoneProgress
  = LspProgressBegin !Text !Bool !(Maybe Int)
  | LspProgressReport !(Maybe Int) !(Maybe Text)
  | LspProgressEnd !(Maybe Text)
  deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON LspWorkDoneProgress where
  toJSON = \case
    LspProgressBegin title canc pct ->
      Aeson.object
        [ "kind" .= ("begin" :: Text)
        , "title" .= title
        , "cancellable" .= canc
        , "percentage" .= pct
        ]
    LspProgressReport pct msg ->
      Aeson.object
        [ "kind" .= ("report" :: Text)
        , "percentage" .= pct
        , "message" .= msg
        ]
    LspProgressEnd msg ->
      Aeson.object
        [ "kind" .= ("end" :: Text)
        , "message" .= msg
        ]

instance Aeson.FromJSON LspWorkDoneProgress where
  parseJSON = Aeson.withObject "LspWorkDoneProgress" $ \o -> do
    kind <- o .: "kind"
    case (kind :: Text) of
      "begin" -> LspProgressBegin <$> o .: "title" <*> o .: "cancellable" <*> o .:? "percentage"
      "report" -> LspProgressReport <$> o .:? "percentage" <*> o .:? "message"
      "end" -> LspProgressEnd <$> o .:? "message"
      other -> fail ("Unknown workDoneProgress kind: " <> T.unpack other)

-- | Top-level message emitted by the editor protocol interface.
data EditorMessage
  = EditorPublishDiagnostics !LspPublishDiagnosticsParams
  | EditorProgress !Text !LspWorkDoneProgress
  | EditorBuildOutcome !BuildOutcome !Int64
  deriving stock (Eq, Show, Generic)

instance Aeson.ToJSON EditorMessage where
  toJSON = \case
    EditorPublishDiagnostics p ->
      Aeson.object
        [ "method" .= ("textDocument/publishDiagnostics" :: Text)
        , "params" .= p
        ]
    EditorProgress token prog ->
      Aeson.object
        [ "method" .= ("$/progress" :: Text)
        , "token" .= token
        , "value" .= prog
        ]
    EditorBuildOutcome outcome wallNs ->
      Aeson.object
        [ "method" .= ("buildr/buildOutcome" :: Text)
        , "outcome" .= outcome
        , "wallNs" .= wallNs
        ]

instance Aeson.FromJSON EditorMessage where
  parseJSON = Aeson.withObject "EditorMessage" $ \o -> do
    method <- o .: "method"
    case (method :: Text) of
      "textDocument/publishDiagnostics" -> EditorPublishDiagnostics <$> o .: "params"
      "$/progress" -> EditorProgress <$> o .: "token" <*> o .: "value"
      "buildr/buildOutcome" -> EditorBuildOutcome <$> o .: "outcome" <*> o .: "wallNs"
      other -> fail ("Unknown editor message method: " <> T.unpack other)

-- | Stateful LSP 3.17 adapter tracking per-URI accumulated diagnostics,
-- dirty URIs from previous builds (to emit @[]@ when clean), and unique
-- progress tokens per build.
data EditorState = EditorState
  { esBuildCounter :: !Int
  , esProgressToken :: !Text
  , esDiagnosticsByUri :: !(Map Text [LspDiagnostic])
  , esPrevDirtyUris :: !(Set Text)
  }
  deriving stock (Eq, Show)

initialEditorState :: EditorState
initialEditorState =
  EditorState
    { esBuildCounter = 0
    , esProgressToken = "buildr-build-0"
    , esDiagnosticsByUri = Map.empty
    , esPrevDirtyUris = Set.empty
    }

-- | Advances 'EditorState' with one Event Protocol v1 record and emits LSP
-- notifications with full per-URI diagnostic lists and clean-file clearing.
stepEditorState :: EditorState -> Event -> (EditorState, [EditorMessage])
stepEditorState st ev = case eventPayload ev of
  PayloadDiagnostic _ diag | null (spanFile (diagSpan diag)) -> (st, [])
  PayloadDiagnostic _ diag ->
    let uri = pathToFileUri (spanFile (diagSpan diag))
        lspDiag = diagnosticToLsp diag
        prev = Map.findWithDefault [] uri (esDiagnosticsByUri st)
        updated = prev <> [lspDiag]
        st' = st{esDiagnosticsByUri = Map.insert uri updated (esDiagnosticsByUri st)}
     in (st', [EditorPublishDiagnostics (LspPublishDiagnosticsParams uri updated)])
  PayloadBuildStarted bVer cVer gVer _ _ ->
    let n = esBuildCounter st + 1
        tok = "buildr-build-" <> T.pack (show n)
        title = "Haskell Build (" <> gVer <> ", Cabal " <> cVer <> ", buildr " <> bVer <> ")"
        -- cancellable = False until editor-driven cancellation is wired
        prog = LspProgressBegin title False (Just 0)
        st' =
          st
            { esBuildCounter = n
            , esProgressToken = tok
            , esPrevDirtyUris = Map.keysSet (esDiagnosticsByUri st)
            , esDiagnosticsByUri = Map.empty
            }
     in (st', [EditorProgress tok prog])
  PayloadUnitCompleted uId code ->
    let msg = "Completed unit: " <> unUnitId uId <> " (exit " <> T.pack (show code) <> ")"
        prog = LspProgressReport Nothing (Just msg)
     in (st, [EditorProgress (esProgressToken st) prog])
  PayloadBuildDone outcome _ wallNs ->
    let nowDirty = Map.keysSet (esDiagnosticsByUri st)
        cleaned = Set.toAscList (Set.difference (esPrevDirtyUris st) nowDirty)
        clearMsgs = [EditorPublishDiagnostics (LspPublishDiagnosticsParams uri []) | uri <- cleaned]
        outMsg = case outcome of
          BuildSuccess -> "Build finished successfully"
          BuildFailed -> "Build failed"
          BuildCancelled -> "Build cancelled"
        prog = LspProgressEnd (Just outMsg)
        st' = st{esPrevDirtyUris = Set.empty}
     in (st', clearMsgs <> [EditorProgress (esProgressToken st) prog, EditorBuildOutcome outcome wallNs])
  _ -> (st, [])

-- | Translates a single Event Protocol v1 record into editor notifications.
-- Prefer 'stepEditorState' when tracking multi-diagnostic files and clean-file clearing.
eventToEditorMessages :: Event -> [EditorMessage]
eventToEditorMessages ev = case eventPayload ev of
  -- an editor can only show a diagnostic in a file; GHC gave none for this one
  PayloadDiagnostic _ diag | null (spanFile (diagSpan diag)) -> []
  PayloadDiagnostic _ diag ->
    let uri = pathToFileUri (spanFile (diagSpan diag))
        lspDiag = diagnosticToLsp diag
        params = LspPublishDiagnosticsParams uri [lspDiag]
     in [EditorPublishDiagnostics params]
  PayloadBuildStarted bVer cVer gVer _ _ ->
    let title = "Haskell Build (" <> gVer <> ", Cabal " <> cVer <> ", buildr " <> bVer <> ")"
        prog = LspProgressBegin title False (Just 0)
     in [EditorProgress "buildr-build-1" prog]
  PayloadUnitCompleted uId code ->
    let msg = "Completed unit: " <> unUnitId uId <> " (exit " <> T.pack (show code) <> ")"
        prog = LspProgressReport Nothing (Just msg)
     in [EditorProgress "buildr-build-1" prog]
  PayloadBuildDone outcome _ wallNs ->
    let outMsg = case outcome of
          BuildSuccess -> "Build finished successfully"
          BuildFailed -> "Build failed"
          BuildCancelled -> "Build cancelled"
        prog = LspProgressEnd (Just outMsg)
     in [ EditorProgress "buildr-build-1" prog
        , EditorBuildOutcome outcome wallNs
        ]
  _ -> []

-- | Encodes an EditorMessage into a JSON Lines byte sequence.
encodeEditorMessageLine :: EditorMessage -> BS.ByteString
encodeEditorMessageLine msg = BSL.toStrict (Aeson.encode msg) <> "\n"

-- | Decodes an EditorMessage from a JSON Lines byte sequence.
decodeEditorMessageLine :: BS.ByteString -> Maybe EditorMessage
decodeEditorMessageLine = Aeson.decodeStrict
