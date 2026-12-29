{-# LANGUAGE DerivingStrategies #-}

-- |
-- Module      : Buildr.Event.Validate
-- Description : Strict Event Protocol v1 stream validator ().
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Event.Validate
  ( StreamFinality (..)
  , StreamValidationResult (..)
  , validateEventLines
  , validateEventStream
  ) where

import Buildr.Event.Protocol
  ( Event (..)
  , EventPayload (..)
  , currentProtocolVersion
  , encodeEventLine
  )
import Data.Aeson (decodeStrict)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T

-- | Decodes and strictly validates an Event Protocol v1 JSONL stream.
data StreamFinality
  = StreamComplete
  | StreamIncomplete !Text
  deriving stock (Eq, Show)

data StreamValidationResult = StreamValidationResult
  { svrAcceptedEvents :: ![Event]
  -- ^ accepted for model reduction (excludes trailing events after BuildDone)
  , svrAllEvents :: ![Event]
  -- ^ all decoded events (including trailing events)
  , svrAnomalies :: ![Text]
  -- ^ protocol anomaly messages
  , svrFinality :: !StreamFinality
  , svrSkippedUnknown :: !Int
  -- ^ unknown event kinds ignored for forward compatibility
  , svrMalformedCount :: !Int
  -- ^ unparseable lines
  }
  deriving stock (Eq, Show)

knownEventKinds :: [Text]
knownEventKinds =
  [ "BuildStarted"
  , "PlanReady"
  , "GraphKnown"
  , "UnitStarted"
  , "UnitCompleted"
  , "UnitFailed"
  , "UnitStopped"
  , "ModuleStarted"
  , "ModulePhase"
  , "ModuleFinished"
  , "ModuleSkipped"
  , "Diagnostic"
  , "Opaque"
  , "SlotsChanged"
  , "Linking"
  , "BuildDone"
  ]

isWorkPayload :: EventPayload -> Bool
isWorkPayload = \case
  PayloadBuildStarted{} -> False
  PayloadSlotsChanged{} -> False
  _ -> True

-- | Strictly validates raw JSONL lines against Protocol v1 rules:
-- @v == 1@, strictly increasing @seq > 0@, non-negative @t@ (timestamp regressions
-- are recorded as anomalies but never drop events so replay matches live order),
-- @BuildStarted@ at most once before work, @BuildDone@ at most once and terminal
-- (missing @BuildDone@ marks the stream 'StreamIncomplete'), unknown kinds
-- validated on common envelope fields then skipped with anomaly, malformed JSON
-- marks stream 'StreamIncomplete'.
validateEventLines :: [BS.ByteString] -> StreamValidationResult
validateEventLines rawLines =
  let (acc, allEvs, anoms, malformed, unk, _pSeq, _pT, _sawStart, _sawWork, sawDone) =
        foldl' step ([], [], [], 0 :: Int, 0 :: Int, Nothing :: Maybe Int64, Nothing :: Maybe Int64, False, False, False) (zip [1 :: Int ..] rawLines)
      finality
        | malformed > 0 = StreamIncomplete ("stream contains " <> T.pack (show malformed) <> " malformed JSON line(s)")
        | not sawDone = StreamIncomplete "stream ended without BuildDone"
        | otherwise = StreamComplete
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
                  Just k
                    | k `notElem` knownEventKinds ->
                        if hasValidEnvelope val
                          then (acc, allEvs, ("line " <> showT lineNo <> ": unknown event kind '" <> k <> "' ignored") : anoms, mal, unk + 1, pSeq, pT, sawStart, sawWork, sawDone)
                          else (acc, allEvs, ("line " <> showT lineNo <> ": unknown event kind '" <> k <> "' has invalid envelope") : anoms, mal + 1, unk, pSeq, pT, sawStart, sawWork, sawDone)
                  _ ->
                    (acc, allEvs, ("line " <> showT lineNo <> ": invalid Event Protocol v1 record") : anoms, mal + 1, unk, pSeq, pT, sawStart, sawWork, sawDone)
  extractKind (Aeson.Object o) =
    case Aeson.fromJSON (fromMaybe Aeson.Null (KM.lookup "kind" o)) of
      Aeson.Success (k :: Text) -> Just k
      Aeson.Error _ -> Nothing
  extractKind _ = Nothing
  hasValidEnvelope (Aeson.Object o) =
    let isInt k = case KM.lookup k o of Just (Aeson.Number _) -> True; _ -> False
        isStr k = case KM.lookup k o of Just (Aeson.String _) -> True; _ -> False
     in isInt "v" && isInt "seq" && isInt "t" && isStr "src" && isStr "valueKind"
  hasValidEnvelope _ = False
  acceptEvent (acc, allEvs, anoms, mal, unk, pSeq, pT, sawStart, sawWork, sawDone) lineNo ev =
    let vOk = eventVersion ev == currentProtocolVersion
        s = eventSeq ev
        t = eventTimestamp ev
        sOk = s > 0 && maybe True (s >) pSeq
        tNonNeg = t >= 0
        tRegressed = tNonNeg && maybe False (t <) pT
        -- Order strictly by seq: timestamp regression is noted as data, never dropped (D3).
        baseValid = vOk && sOk && tNonNeg
        anoms1 =
          ["line " <> showT lineNo <> ": unsupported protocol version " <> showT (eventVersion ev) | not vOk]
            <> ["line " <> showT lineNo <> ": non-monotonic or invalid seq " <> showT s | not sOk]
            <> ["line " <> showT lineNo <> ": negative timestamp " <> showT t | not tNonNeg]
            <> ["line " <> showT lineNo <> ": timestamp regression " <> showT t <> " (kept in seq order)" | tRegressed]
        (pAnoms, sawStart', sawWork', sawDone', include) = case eventPayload ev of
          PayloadBuildStarted{}
            | sawDone -> (["line " <> showT lineNo <> ": trailing BuildStarted after BuildDone"], sawStart, sawWork, sawDone, False)
            | sawStart -> (["line " <> showT lineNo <> ": duplicate BuildStarted"], True, sawWork, sawDone, False)
            | sawWork -> (["line " <> showT lineNo <> ": BuildStarted after work event"], True, True, sawDone, False)
            | baseValid -> ([], True, sawWork, sawDone, True)
            | otherwise -> ([], sawStart, sawWork, sawDone, False)
          PayloadBuildDone{}
            | sawDone -> (["line " <> showT lineNo <> ": duplicate BuildDone"], sawStart, sawWork, True, False)
            | baseValid -> ([], sawStart, True, True, True)
            | otherwise -> ([], sawStart, sawWork, sawDone, False)
          pl
            | sawDone -> (["line " <> showT lineNo <> ": trailing event after BuildDone"], sawStart, sawWork, True, False)
            | baseValid -> ([], sawStart, sawWork || isWorkPayload pl, sawDone, True)
            | otherwise -> ([], sawStart, sawWork, sawDone, False)
        nextAcc = if include then ev : acc else acc
        nextSeq = if sOk then Just s else pSeq
        nextT = if tNonNeg then Just (maybe t (max t) pT) else pT
     in (nextAcc, ev : allEvs, reverse (anoms1 <> pAnoms) <> anoms, mal, unk, nextSeq, nextT, sawStart', sawWork', sawDone')
  showT :: (Show a) => a -> Text
  showT = T.pack . show

-- | Validates an already-decoded list of events using the same Protocol v1 rules.
validateEventStream :: [Event] -> StreamValidationResult
validateEventStream = validateEventLines . map encodeEventLine
