-- |
-- Module      : Buildr.Hinsight
-- Description : Integration and version-gate checks for the hinsight explanation engine.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Implements the exact-version gate and explanation protocol defined in §15 of
-- the vision document. All analyses run in a separate process, never pinned by
-- buildr, and only proceed on an exact string match with hinsight's supported GHC.
module Buildr.Hinsight
  ( -- * Version Gate (§15)
    HinsightGate (..)
  , checkHinsightGate
  , formatGateNote

    -- * Typed Holes & Fits (§14, §15)
  , HoleFit (..)
  , DiagnosticExplanation (..)
  , parseHoleFits
  , parseHoleFitsFromText
  , formatExplanation
  , applyHoleFitToFile
  , applyHoleFitToFileChecked

    -- * On-Demand Explanation (§15)
  , requestExplanation
  ) where

import Buildr.Event (DiagnosticPayload (..), SourceSpan (..))
import Buildr.Exception (renderException, trySync)
import Buildr.Utf8 (writeFileAtomic)
import Control.Exception (displayException)
import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Char (isAlphaNum, isDigit)
import Data.List (unsnoc)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import GHC.Generics (Generic)
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

-- | Outcome of evaluating the exact GHC version gate (§15).
data HinsightGate
  = -- | Exact string match between project GHC and hinsight's supported version.
    GateMatched !Text
  | -- | Mismatch: (hinsight supported version, project GHC version).
    GateMismatched !Text !Text
  | -- | The 'hinsight' executable was not found on PATH.
    GateMissing
  | -- | An IO or execution error occurred during gate verification.
    GateFailed !Text
  deriving stock (Eq, Show, Generic)

instance ToJSON HinsightGate
instance FromJSON HinsightGate

-- | Renders the honest gate note required by §6 and §15.
formatGateNote :: HinsightGate -> Text
formatGateNote = \case
  GateMatched ver ->
    "hinsight ready (exact match: GHC " <> ver <> ")"
  GateMismatched supported project ->
    "explanations unavailable: hinsight supports GHC " <> supported <> ", this project uses " <> project
  GateMissing ->
    "explanations unavailable: hinsight not found on PATH"
  GateFailed err ->
    "explanations unavailable: " <> err

-- | A typed-hole suggestion candidate (§14, §15).
data HoleFit = HoleFit
  { hfIndex :: !Int
  -- ^ 1..9 keyboard selector key.
  , hfExpr :: !Text
  -- ^ Suggested expression candidate.
  , hfType :: !Text
  -- ^ Inferred type signature.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON HoleFit
instance FromJSON HoleFit

-- | Detailed diagnostic explanation produced on demand (§15).
data DiagnosticExplanation = DiagnosticExplanation
  { deSpan :: !SourceSpan
  , deCode :: !(Maybe Int)
  , deSummary :: !Text
  , deHoleFits :: ![HoleFit]
  , deTypeDiff :: !(Maybe Text)
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON DiagnosticExplanation
instance FromJSON DiagnosticExplanation

-- | Extracts the first line safely without partial functions.
safeHeadLine :: String -> Text
safeHeadLine s = case lines s of
  (l : _) -> T.strip (T.pack l)
  [] -> ""

-- | Queries hinsight --supported-ghc and compares against the project's exact GHC version (§15).
checkHinsightGate :: Text -> IO HinsightGate
checkHinsightGate projectGhc = do
  mExe <- findExecutable "hinsight"
  case mExe of
    Nothing -> pure GateMissing
    Just exePath -> do
      result <- trySync (readProcessWithExitCode exePath ["--supported-ghc"] "")
      case result of
        Left err -> pure (GateFailed (renderException err))
        Right (ExitSuccess, stdoutStr, _) ->
          let supported = safeHeadLine stdoutStr
              proj = T.strip projectGhc
           in if not (T.null supported) && supported == proj
                then pure (GateMatched supported)
                else pure (GateMismatched supported proj)
        Right (ExitFailure c, _, stderrStr) ->
          let msg = if null stderrStr then "exit code " <> show c else safeFirstLine stderrStr
           in pure (GateFailed (T.pack msg))
 where
  safeFirstLine s = case lines s of
    (l : _) -> l
    [] -> "unknown error"

-- | Parses typed-hole fit lines from GHC 9.10 compiler diagnostic messages.
parseHoleFits :: [Text] -> [HoleFit]
parseHoleFits msgs =
  let fullText = T.unlines msgs
   in parseHoleFitsFromText fullText

-- | Parses numbered or unnumbered typed hole fits from formatted text.
parseHoleFitsFromText :: Text -> [HoleFit]
parseHoleFitsFromText fullText =
  let allLines = map T.strip (T.lines fullText)
      candidateLines = filter isFitLine allLines
      fits = mapMaybe parseSingleFit (zip [1 .. 9] candidateLines)
   in take 9 fits
 where
  isFitLine l =
    "::" `T.isInfixOf` l
      && not ("Found hole:" `T.isPrefixOf` l)
      && not ("Valid hole fits include" `T.isPrefixOf` l)
      && not ("Valid substitutions include" `T.isPrefixOf` l)

  parseSingleFit (idx, line) =
    let clean = stripLeadingNumber line
        parts = T.splitOn "::" clean
     in case parts of
          (expr : rest) ->
            let exprClean = T.strip expr
                typeClean = T.strip (T.intercalate "::" rest)
                -- Drop trailing annotations like "(bound at ...)"
                typeNoBound = case T.splitOn "(bound at" typeClean of
                  (t : _) -> T.strip t
                  [] -> typeClean
             in if not (T.null exprClean) && not (T.null typeNoBound)
                  then Just (HoleFit idx exprClean typeNoBound)
                  else Nothing
          [] -> Nothing

  -- Only strip numeric list prefixes like "1. foo" or "2) bar", never
  -- unnumbered numeric expressions like "42 :: Int" (audit F-12).
  stripLeadingNumber l =
    let s = T.stripStart l
        (digits, rest) = T.span isDigit s
     in if not (T.null digits) && case T.uncons rest of Just (c, _) -> c == '.' || c == ')'; Nothing -> False
          then T.stripStart (T.drop 1 rest)
          else s

-- | Formats diagnostic explanation and any available hole fits for rendering.
formatExplanation :: DiagnosticExplanation -> Text
formatExplanation expl =
  let header = "  [Explanation" <> maybe "" (\c -> " (GHC-" <> T.pack (show c) <> ")") (deCode expl) <> "]"
      summaryLines = map ("    " <>) (T.lines (deSummary expl))
      fitLines =
        if null (deHoleFits expl)
          then []
          else
            "    Typed-hole suggestions (press 1-9 to accept):"
              : map formatFit (deHoleFits expl)
   in T.unlines ([header] <> summaryLines <> fitLines)
 where
  formatFit (HoleFit idx expr ty) =
    "      [" <> T.pack (show idx) <> "] " <> expr <> " :: " <> ty

-- | Requests an on-demand error explanation respecting the §15 exact-version gate.
requestExplanation :: HinsightGate -> DiagnosticPayload -> IO (Either Text DiagnosticExplanation)
requestExplanation gate diag = case gate of
  GateMatched _ -> do
    mExe <- findExecutable "hinsight"
    case mExe of
      Nothing -> pure (Left (formatGateNote GateMissing))
      Just exe -> do
        let sp = diagSpan diag
            codeArgs = case diagCode diag of
              Just c -> ["--code", show c]
              Nothing -> []
            args =
              [ "explain"
              , "--file"
              , spanFile sp
              , "--line"
              , show (spanStartLine sp)
              , "--col"
              , show (spanStartCol sp)
              ]
                <> codeArgs
        res <- trySync (readProcessWithExitCode exe args "")
        case res of
          Right (ExitSuccess, stdoutStr, _) ->
            let fits = parseHoleFits (diagMessage diag <> diagHints diag)
                summary = T.pack stdoutStr
             in pure (Right (DiagnosticExplanation sp (diagCode diag) summary fits Nothing))
          _ ->
            let fits = parseHoleFits (diagMessage diag <> diagHints diag)
                fallbackSummary = T.intercalate "\n" (diagMessage diag)
             in pure (Right (DiagnosticExplanation sp (diagCode diag) fallbackSummary fits Nothing))
  otherGate ->
    -- When gate is not matched, policy requires NEVER invoking hinsight.
    -- However, GHC's own typed-hole fits are safely extracted.
    let fits = parseHoleFits (diagMessage diag <> diagHints diag)
        note = formatGateNote otherGate
     in if null fits
          then pure (Left note)
          else pure (Right (DiagnosticExplanation (diagSpan diag) (diagCode diag) note fits Nothing))

-- | Replaces a typed-hole span in a source file with an accepted fit candidate
-- (§12.6, §15, audit F-12). Delegates to 'applyHoleFitToFileChecked' without a
-- caller-supplied snapshot hash.
applyHoleFitToFile :: FilePath -> SourceSpan -> HoleFit -> IO (Either Text ())
applyHoleFitToFile = applyHoleFitToFileChecked Nothing

-- | Stale-safe, atomic typed-hole substitution (audit F-12):
--   * verifies optional source FNV-1a snapshot hash;
--   * handles single-line and multi-line spans;
--   * confirms the exact span currently holds a typed hole (@_@ or @_ident@);
--   * preserves CRLF vs LF endings and trailing newline presence;
--   * writes via same-directory temp file + atomic rename ('writeFileAtomic').
applyHoleFitToFileChecked :: Maybe Word64 -> FilePath -> SourceSpan -> HoleFit -> IO (Either Text ())
applyHoleFitToFileChecked mExpectedHash path sp fit = do
  exists <- doesFileExist path
  if not exists
    then pure (Left ("Source file not found: " <> T.pack path))
    else do
      rawRes <- trySync (BS.readFile path)
      case rawRes of
        Left err -> pure (Left ("Failed to read file: " <> renderException err))
        Right rawBytes
          | Just expected <- mExpectedHash
          , fnv64 rawBytes /= expected ->
              pure (Left ("Source file changed since diagnostic snapshot: " <> T.pack path))
          | otherwise ->
              -- Strict UTF-8 decode from the already-read bytes: refuses to rewrite
              -- non-UTF-8 source files with U+FFFD and avoids a double-read TOCTOU race.
              case TE.decodeUtf8' rawBytes of
                Left err -> pure (Left ("Refusing to edit non-UTF-8 file: " <> T.pack (displayException err)))
                Right content -> case replaceHoleSpan sp (hfExpr fit) content of
                  Left err -> pure (Left err)
                  Right newContent -> do
                    writeRes <- trySync (writeFileAtomic path (BSL.fromStrict (TE.encodeUtf8 newContent)))
                    case writeRes of
                      Left wErr -> pure (Left ("Failed to write file: " <> renderException wErr))
                      Right () -> pure (Right ())
 where
  fnv64 = BS.foldl' (\ !h !b -> (h `xor` fromIntegral b) * 1099511628211) 14695981039346656037
  isHoleToken txt =
    let s = T.strip txt
     in case T.uncons s of
          Just ('_', rest) -> T.all (\c -> isAlphaNum c || c == '_' || c == '\'') rest
          _ -> False
  {- HLINT ignore "Redundant if" -}
  -- Note: HLint flags `if useCrlf then "\r\n" else "\n"` as redundant on Text literals.
  replaceHoleSpan s replacement content =
    let useCrlf = "\r\n" `T.isInfixOf` content
        sep = if useCrlf then "\r\n" else "\n"
        hadTrailingNl = sep `T.isSuffixOf` content || "\n" `T.isSuffixOf` content
        norm = T.replace "\r\n" "\n" content
        rawLines = T.splitOn "\n" norm
        fileLines = case (hadTrailingNl, unsnoc rawLines) of
          (True, Just (initLs, "")) -> initLs
          _ -> rawLines
        sLine = spanStartLine s - 1
        eLine = max sLine (spanEndLine s - 1)
        sCol = max 0 (spanStartCol s - 1)
        eCol = max 0 (spanEndCol s - 1)
     in if sLine < 0 || eLine >= length fileLines
          then Left "Invalid line range for typed-hole substitution"
          else
            let (before, rest1) = splitAt sLine fileLines
                (spanLines, after) = splitAt (eLine - sLine + 1) rest1
                joined = T.intercalate "\n" spanLines
                firstLen = maybe 0 T.length (safeHead spanLines)
                lastLen = maybe 0 T.length (safeLast spanLines)
                endOffset =
                  if sLine == eLine
                    then max sCol (min firstLen eCol)
                    else T.length joined - max 0 (lastLen - min lastLen eCol)
                prefix = T.take sCol joined
                oldSpan = T.take (max 0 (endOffset - sCol)) (T.drop sCol joined)
                suffix = T.drop endOffset joined
             in if not (isHoleToken oldSpan)
                  then Left ("Expected typed hole at span, found: " <> T.take 32 oldSpan)
                  else
                    let replaced = T.replace "\n" sep (prefix <> replacement <> suffix)
                        rebuilt = T.intercalate sep (before <> [replaced] <> after)
                     in Right (if hadTrailingNl then rebuilt <> sep else rebuilt)
  safeHead (x : _) = Just x
  safeHead [] = Nothing
  safeLast [] = Nothing
  safeLast [x] = Just x
  safeLast (_ : xs) = safeLast xs
