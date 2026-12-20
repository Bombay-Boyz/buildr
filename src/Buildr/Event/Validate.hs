{-# LANGUAGE DerivingStrategies #-}
-- |
-- Module      : Buildr.Event.Validate
-- Description : Strict Event Protocol v1 stream validator (audit F-18).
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
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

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
