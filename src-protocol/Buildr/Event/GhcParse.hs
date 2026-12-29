{-# LANGUAGE DerivingStrategies #-}

-- |
-- Module      : Buildr.Event.GhcParse
-- Description : Parsers for GHC stdout/timings/JSON diagnostics and Cabal lifecycle lines.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Event.GhcParse
  ( parseTimingLine
  , parseTimingLineUs
  , GhcStdoutLine (..)
  , parseGhcStdoutLine
  , DumpJoin
  , stepDumpJoin
  , flushDumpJoin
  , parseCabalLifecycleLine
  , parseGhcDiagnosticJson
  ) where

import Buildr.Event.Protocol
  ( DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , EventPayload (..)
  , ModuleName (..)
  , SourceSpan (..)
  , UnitId (..)
  )
import Control.Monad (guard)
import Data.Aeson (FromJSON (..), decodeStrict, withObject, (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Foldable (toList)
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Generics (Generic)
import Text.Read (readMaybe)

parseFiniteNonNegMs :: Text -> Maybe Double
parseFiniteNonNegMs txt = do
  d <- readMaybe (T.unpack txt)
  if isNaN d || isInfinite d || d < 0.0 || d > 9.0e18
    then Nothing
    else Just d

-- | Purely parses a GHC @-ddump-timings@ line into @(phaseName, ms, us, allocBytes)@,
-- preserving microsecond precision (e.g. @0.250@ ms becomes @250@ µs) without
-- rounding sub-millisecond phases away.
parseTimingLineUs :: Text -> Maybe (Text, Int64, Int64, Int64)
parseTimingLineUs line = do
  allocTxt <- findPref "alloc="
  timeTxt <- findPref "time="
  alloc <- readMaybe (T.unpack allocTxt) :: Maybe Int64
  timeMsD <- parseFiniteNonNegMs timeTxt
  guard (alloc >= 0)
  let phaseWords = takeWhile (\w -> not (T.isPrefixOf "alloc=" w) && not (T.isPrefixOf "time=" w)) ws
      rawPhase = T.unwords phaseWords
      cleanPhase = T.dropWhileEnd (== ':') (fst (T.breakOn " (" (T.takeWhile (/= '[') rawPhase)))
      phaseName = if T.null (T.strip cleanPhase) then "phase" else T.strip cleanPhase
      timeMs = max 0 (round timeMsD :: Int64)
      timeUs = max 0 (round (timeMsD * 1000.0) :: Int64)
  pure (phaseName, timeMs, timeUs, alloc)
 where
  ws = T.words line
  findPref pref = case filter (T.isPrefixOf pref) ws of
    (w : _) -> Just (T.drop (T.length pref) w)
    [] -> Nothing

-- | Purely parses a GHC @-ddump-timings@ line into @(phaseName, ms, allocBytes)@.
-- GHC reports @time=@ in milliseconds; sub-0.5 ms phases round to @0 ms@ honestly
-- (never clamped to 1 ms), and non-finite or negative values are rejected.
parseTimingLine :: Text -> Maybe (Text, Int64, Int64)
parseTimingLine line = do
  (phaseName, timeMs, _timeUs, alloc) <- parseTimingLineUs line
  pure (phaseName, timeMs, alloc)

-- | Classification of one line of GHC @--make@ stdout as seen by the wrapper.
data GhcStdoutLine
  = -- | @[k of n] Compiling M ( src, obj[, dyn_obj] ) [reason]@
    GhcCompiling !Int !Int !ModuleName !FilePath !FilePath !(Maybe Text)
  | -- | @-ddump-timings@ result: module (when GHC names one), phase, ms, alloc bytes
    GhcTiming !(Maybe Text) !Text !Int64 !Int64
  | -- | other @-ddump-timings@ output (@*** Phase [M]:@ headers, garbled
    --   interleavings under @-j@); never shown to the user
    GhcDumpNoise
  | -- | anything else; forwarded to the user unchanged
    GhcOther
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
        Nothing -> GhcDumpNoise
  | otherwise = GhcOther
 where
  line = T.strip raw
  -- The module is the last @[...]@ before the final @]:@.
  bracketed l =
    let (beforeColon, rest) = T.breakOnEnd "]:" l
        stripped = T.dropEnd 2 beforeColon
        m = T.takeWhileEnd (/= '[') stripped
     in if T.null rest || T.null beforeColon || T.null m || T.any (== ' ') m || m == stripped then Nothing else Just m
  compiling = do
    rest0 <- T.stripPrefix "[" line
    let (kTxt, rest1) = T.breakOn " of " rest0
    rest2 <- T.stripPrefix " of " rest1
    let (nTxt, rest3) = T.breakOn "]" rest2
    rest4 <- T.stripPrefix "]" rest3
    k <- readMaybe (T.unpack (T.strip kTxt))
    n <- readMaybe (T.unpack (T.strip nTxt))
    guard (k > 0 && k <= n)
    rest5 <- T.stripPrefix "Compiling " (T.stripStart rest4)
    let (modTxt, rest6) = T.breakOn "(" rest5
        modName = T.strip modTxt
        -- Find the matching closing ')' for the opening '(' right after the module name,
        -- handling nested parens inside paths or reasons (R-M23).
        afterOpen = T.drop 1 rest6
        (inside, afterClose) = splitBalancedParen 1 "" afterOpen
        reason =
          let r0 = T.strip afterClose
           in if T.null r0 then Nothing else Just (T.dropAround (`elem` ['[', ']']) r0)
        parts = map (T.dropAround (== '"') . T.strip) (T.splitOn "," inside)
    if T.null modName || T.any (== ' ') modName || T.null rest6
      then Nothing
      else case parts of
        (src : obj : _) -> Just (GhcCompiling k n (ModuleName modName) (T.unpack src) (T.unpack obj) reason)
        [src] -> Just (GhcCompiling k n (ModuleName modName) (T.unpack src) "" reason)
        [] -> Just (GhcCompiling k n (ModuleName modName) "" "" reason)
  splitBalancedParen :: Int -> Text -> Text -> (Text, Text)
  splitBalancedParen 0 acc rest = (T.dropEnd 1 acc, rest)
  splitBalancedParen depth acc rest = case T.uncons rest of
    Nothing -> (acc, "")
    Just (c, xs)
      | c == '(' -> splitBalancedParen (depth + 1) (T.snoc acc c) xs
      | c == ')' -> splitBalancedParen (depth - 1) (T.snoc acc c) xs
      | otherwise -> splitBalancedParen depth (T.snoc acc c) xs

-- | Bounded pending multi-line dump entry: @(reversedChunks, lineCount, byteCount, depth)@.
type DumpJoin = Maybe ([Text], Int, Int, Int)

maxDumpJoinLines :: Int
maxDumpJoinLines = 16

maxDumpJoinBytes :: Int
maxDumpJoinBytes = 16_384

-- | Joins GHC dump entries that span several lines with strict line and byte
-- bounds so an unmatched bracket never buffers or swallows stdout forever (R-H17).
stepDumpJoin :: DumpJoin -> Text -> (DumpJoin, Maybe Text)
stepDumpJoin pending line = case pending of
  Just (chunks, lnCnt, byteCnt, depth) ->
    let trimmed = T.strip line
        chunks' = trimmed : chunks
        lnCnt' = lnCnt + 1
        byteCnt' = byteCnt + T.length trimmed + 1
        depth' = depth + bracketDelta line
     in if depth' <= 0 || lnCnt' >= maxDumpJoinLines || byteCnt' >= maxDumpJoinBytes
          then (Nothing, Just (T.unwords (reverse chunks')))
          else (Just (chunks', lnCnt', byteCnt', depth'), Nothing)
  Nothing
    | startsDump && d > 0 ->
        let first = T.stripEnd line
         in (Just ([first], 1, T.length first, d), Nothing)
    | otherwise -> (Nothing, Just line)
 where
  d = bracketDelta line
  l = T.stripStart line
  startsDump = "*** " `T.isPrefixOf` l || "Simplifier" `T.isPrefixOf` l

-- | At end of stream: an unfinished entry is released as-is.
flushDumpJoin :: DumpJoin -> Maybe Text
flushDumpJoin = fmap (\(chunks, _, _, _) -> T.unwords (reverse chunks))

bracketDelta :: Text -> Int
bracketDelta = T.foldl' (\n c -> n + open c - close c) 0
 where
  open c = if c `elem` ("([{" :: String) then 1 else 0
  close c = if c `elem` (")]}" :: String) then 1 else 0

-- | Purely parses Cabal stdout lifecycle lines to detect unit progress.
parseCabalLifecycleLine :: Text -> Maybe EventPayload
parseCabalLifecycleLine rawLine =
  let line = T.strip rawLine
      ws = T.words line
   in case ws of
        ("Starting" : pkg : _) ->
          Just (PayloadUnitStarted (cleanPkg pkg))
        ("Building" : "library" : "for" : pkg : _) ->
          Just (PayloadUnitStarted (cleanPkg pkg))
        ("Building" : "library" : _sub : "for" : pkg : _) ->
          Just (PayloadUnitStarted (cleanPkg pkg))
        ("Building" : "foreign" : "library" : _fl : "for" : pkg : _) ->
          Just (PayloadUnitStarted (cleanPkg pkg))
        ("Building" : "executable" : _exe : "for" : pkg : _) ->
          Just (PayloadUnitStarted (cleanPkg pkg))
        ("Building" : "test" : "suite" : _tst : "for" : pkg : _) ->
          Just (PayloadUnitStarted (cleanPkg pkg))
        ("Building" : "benchmark" : _bn : "for" : pkg : _) ->
          Just (PayloadUnitStarted (cleanPkg pkg))
        ("Building" : pkg : _)
          | pkg `elem` ["library", "executable", "test", "benchmark", "foreign"] -> Nothing
          | otherwise -> Just (PayloadUnitStarted (cleanPkg pkg))
        ("Installing" : pkg : _)
          | pkg `elem` ["library", "executable", "test", "benchmark", "foreign"] -> Nothing
          | otherwise -> Just (PayloadUnitCompleted (cleanPkg pkg) 0)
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
  { rgpLine :: !(Maybe Int)
  , rgpColumn :: !(Maybe Int)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON RawGhcPoint where
  parseJSON = withObject "RawGhcPoint" $ \o ->
    RawGhcPoint <$> o .:? "line" <*> o .:? "column"

-- | Intermediate representation for source spans in GHC JSON diagnostics.
data RawGhcSpan = RawGhcSpan
  { rgsFile :: !(Maybe FilePath)
  , rgsStart :: !(Maybe RawGhcPoint)
  , rgsEnd :: !(Maybe RawGhcPoint)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON RawGhcSpan where
  parseJSON = withObject "RawGhcSpan" $ \o ->
    RawGhcSpan <$> o .:? "file" <*> o .:? "start" <*> o .:? "end"

-- | Intermediate representation for diagnostic reason flags emitted by GHC 9.14+ (JSON v1.1).
newtype RawGhcReason = RawGhcReason
  { rgrFlags :: Maybe [Text]
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON RawGhcReason where
  parseJSON = withObject "RawGhcReason" $ \o ->
    RawGhcReason <$> o .:? "flags"

-- | Raw GHC compiler diagnostic payload emitted under @-fdiagnostics-as-json@.
data RawGhcDiagnostic = RawGhcDiagnostic
  { rgdSeverity :: !DiagnosticSeverity
  , rgdCode :: !(Maybe Int)
  , rgdSpan :: !(Maybe RawGhcSpan)
  , rgdMessage :: ![Text]
  , rgdHints :: !(Maybe [Text])
  , rgdFlag :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON RawGhcDiagnostic where
  parseJSON = withObject "RawGhcDiagnostic" $ \o -> do
    sev <- o .: "severity"
    code <- o .:? "code"
    mSpan <- o .:? "span"
    msgVal <- o .: "message"
    msgs <- case msgVal of
      Aeson.Array arr -> mapM parseJSON (toList arr)
      Aeson.String s -> pure [s]
      _ -> fail "Expected string or array of strings for RawGhcDiagnostic message"
    mHints <- o .:? "hints"
    mFlag <- o .:? "flag"
    mReason <- o .:? "reason"
    let reasonFlag = case mReason >>= rgrFlags of
          Just (f : _) -> Just f
          _ -> Nothing
    pure
      RawGhcDiagnostic
        { rgdSeverity = sev
        , rgdCode = code
        , rgdSpan = mSpan
        , rgdMessage = msgs
        , rgdHints = mHints
        , rgdFlag = case mFlag of
            Just _ -> mFlag
            Nothing -> reasonFlag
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
        , diagCode = rgdCode raw
        , diagSpan = SourceSpan f sLine sCol eLine eCol
        , diagMessage = rgdMessage raw
        , diagHints = hints
        , diagFlag = rgdFlag raw
        }

-- | Purely parses a raw GHC JSON diagnostic line emitted under @-fdiagnostics-as-json@.
-- Accepts GHC 9.10 (v1.0), GHC 9.14+ (v1.1 @reason.flags@), and buildr's internal 'DiagnosticPayload' JSON.
parseGhcDiagnosticJson :: Text -> Maybe DiagnosticPayload
parseGhcDiagnosticJson txt =
  let bs = TE.encodeUtf8 (T.strip txt)
   in case decodeStrict bs :: Maybe DiagnosticPayload of
        Just dp -> Just dp
        Nothing -> case decodeStrict bs :: Maybe RawGhcDiagnostic of
          Just raw -> Just (rawGhcToPayload raw)
          Nothing -> Nothing
