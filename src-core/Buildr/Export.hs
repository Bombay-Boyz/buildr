-- |
-- Module      : Buildr.Export
-- Description : Pure SARIF 2.1.0, Chrome Trace (Perfetto), GitHub step summary, and shell-completion exporters ().
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Export
  ( -- * SARIF 2.1.0 Exporter
    renderSarif

    -- * Chrome Trace / Perfetto Exporter
  , renderChromeTrace

    -- * GitHub Actions Step Summary (Markdown)
  , renderStepSummary

    -- * Shell Completions
  , Shell (..)
  , allShells
  , parseShell
  , shellName
  , renderShellCompletion
  ) where

import Buildr.Analytics (ghcCode)
import Buildr.Event
  ( BuildOutcome (..)
  , DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , Event (..)
  , EventPayload (..)
  , ModuleName (..)
  , SourceSpan (..)
  , UnitId (..)
  , spanKnown
  )
import Buildr.Model
  ( BuildModel (..)
  , DiagnosticRecord (..)
  , bmOutcome
  , countModulesByStatus
  )
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Char (chr, isAlphaNum, isControl, ord, toUpper)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Numeric (showHex)

-- | Renders build diagnostics as a SARIF 2.1.0 JSON document suitable for
-- GitHub Code Scanning and compatible static-analysis consumers.
renderSarif :: Text -> BuildModel -> BSL.ByteString
renderSarif toolVersion model =
  encode $
    object
      [ "$schema" .= ("https://json.schemastore.org/sarif-2.1.0.json" :: Text)
      , "version" .= ("2.1.0" :: Text)
      , "runs"
          .= [ object
                 [ "tool"
                     .= object
                       [ "driver"
                           .= object
                             [ "name" .= ("buildr" :: Text)
                             , "version" .= toolVersion
                             , "informationUri" .= ("https://github.com/Bombay-Boyz/buildr" :: Text)
                             ]
                       ]
                 , "results" .= map (diagToSarifResult . drPayload) (reverse (bmDiagnosticRecords model))
                 ]
             ]
      ]

diagToSarifResult :: DiagnosticPayload -> Value
diagToSarifResult d =
  let level = case diagSeverity d of
        SeverityError -> "error" :: Text
        SeverityWarning -> "warning"
        SeverityInfo -> "note"
      ruleId = case diagCode d of
        Just c -> "GHC-" <> T.justifyRight 5 '0' (T.pack (show c))
        Nothing -> "GHC-unknown"
      msgTxt = T.intercalate "\n" (diagMessage d)
      sp = diagSpan d
      sLine = max 1 (spanStartLine sp)
      sCol = max 1 (spanStartCol sp)
      eLine = max sLine (spanEndLine sp)
      eCol = if eLine == sLine then max sCol (spanEndCol sp) else max 1 (spanEndCol sp)
      encodeSarifUri fp =
        let norm = map (\c -> if c == '\\' then '/' else c) (filter (\c -> ord c >= 0x20 && ord c /= 0x7F) fp)
            bytes = BS.unpack (TE.encodeUtf8 (T.pack norm))
            encByte b =
              let c = chr (fromIntegral b)
               in if b < 128 && (isAlphaNum c || c `elem` ("-_.~/" :: String))
                    then T.singleton c
                    else
                      let h = map toUpper (showHex b "")
                       in T.pack ('%' : if length h == 1 then '0' : h else h)
         in mconcat (map encByte bytes)
      locs
        | spanKnown sp =
            [ object
                [ "physicalLocation"
                    .= object
                      [ "artifactLocation" .= object ["uri" .= encodeSarifUri (spanFile sp)]
                      , "region"
                          .= object
                            [ "startLine" .= sLine
                            , "startColumn" .= sCol
                            , "endLine" .= eLine
                            , "endColumn" .= eCol
                            ]
                      ]
                ]
            ]
        | otherwise = []
   in object
        ( [ "ruleId" .= ruleId
          , "level" .= level
          , "message" .= object ["text" .= msgTxt]
          ]
            <> ["locations" .= locs | not (null locs)]
        )

-- | Renders an Event Protocol v1 stream as a Chrome Trace Event / Perfetto
-- JSON document (@{\"traceEvents\":[...]}@) with microsecond timestamps,
-- integer @tid@s, @Maybe ModuleName@ start-tracking keys, and @UnitStopped@
-- closing spans in chronological emission order (R-H13, R-M24).
renderChromeTrace :: [Event] -> BSL.ByteString
renderChromeTrace events =
  encode $ object ["traceEvents" .= reverse traceEvents]
 where
  (_, _, _, traceEvents) = foldl' step (Map.empty, Map.empty, 1 :: Int, []) events
  toUs :: Int64 -> Double
  toUs ns = fromIntegral (max 0 ns) / 1000.0
  getTid label tids nextTid = case Map.lookup label tids of
    Just tid -> (tid, tids, nextTid)
    Nothing -> (nextTid, Map.insert label nextTid tids, nextTid + 1)
  step ::
    (Map (UnitId, Maybe ModuleName) Int64, Map Text Int, Int, [Value]) ->
    Event ->
    (Map (UnitId, Maybe ModuleName) Int64, Map Text Int, Int, [Value])
  step (starts, tids, nextTid, acc) ev =
    let tsUs = toUs (eventTimestamp ev)
     in case eventPayload ev of
          PayloadUnitStarted uid ->
            let k = (uid, Nothing)
                (tid, tids', nextTid') = getTid (unUnitId uid) tids nextTid
                evObj =
                  object
                    [ "name" .= unUnitId uid
                    , "cat" .= ("unit" :: Text)
                    , "ph" .= ("B" :: Text)
                    , "ts" .= tsUs
                    , "pid" .= (1 :: Int)
                    , "tid" .= tid
                    ]
             in (Map.insert k (eventTimestamp ev) starts, tids', nextTid', evObj : acc)
          PayloadUnitCompleted uid code ->
            let (tid, tids', nextTid') = getTid (unUnitId uid) tids nextTid
                evObj =
                  object
                    [ "name" .= unUnitId uid
                    , "cat" .= ("unit" :: Text)
                    , "ph" .= ("E" :: Text)
                    , "ts" .= tsUs
                    , "pid" .= (1 :: Int)
                    , "tid" .= tid
                    , "args" .= object ["exitCode" .= code]
                    ]
             in (Map.delete (uid, Nothing) starts, tids', nextTid', evObj : acc)
          PayloadUnitFailed uid code _ ->
            let (tid, tids', nextTid') = getTid (unUnitId uid) tids nextTid
                evObj =
                  object
                    [ "name" .= unUnitId uid
                    , "cat" .= ("unit" :: Text)
                    , "ph" .= ("E" :: Text)
                    , "ts" .= tsUs
                    , "pid" .= (1 :: Int)
                    , "tid" .= tid
                    , "args" .= object ["exitCode" .= code, "failed" .= True]
                    ]
             in (Map.delete (uid, Nothing) starts, tids', nextTid', evObj : acc)
          PayloadUnitStopped uid ->
            let (tid, tids', nextTid') = getTid (unUnitId uid) tids nextTid
                evObj =
                  object
                    [ "name" .= unUnitId uid
                    , "cat" .= ("unit" :: Text)
                    , "ph" .= ("E" :: Text)
                    , "ts" .= tsUs
                    , "pid" .= (1 :: Int)
                    , "tid" .= tid
                    , "args" .= object ["stopped" .= True]
                    ]
             in (Map.delete (uid, Nothing) starts, tids', nextTid', evObj : acc)
          PayloadModuleStarted uid m _ _ _ _ _ ->
            let k = (uid, Just m)
             in (Map.insert k (eventTimestamp ev) starts, tids, nextTid, acc)
          PayloadModulePhase uid m phase ms alloc mUs ->
            let (tid, tids', nextTid') = getTid (unUnitId uid) tids nextTid
                durUs = case mUs of
                  Just us | us >= 0 -> fromIntegral us :: Double
                  _ -> fromIntegral (max 0 ms) * 1000.0 :: Double
                argsObj =
                  ["alloc" .= alloc, "ms" .= ms]
                    <> ["us" .= us | Just us <- [mUs]]
                evObj =
                  object
                    [ "name" .= (unModuleName m <> ": " <> phase)
                    , "cat" .= ("phase" :: Text)
                    , "ph" .= ("X" :: Text)
                    , "ts" .= max 0 (tsUs - durUs)
                    , "dur" .= durUs
                    , "pid" .= (1 :: Int)
                    , "tid" .= tid
                    , "args" .= object argsObj
                    ]
             in (starts, tids', nextTid', evObj : acc)
          PayloadModuleFinished uid m ->
            let k = (uid, Just m)
                (tid, tids', nextTid') = getTid (unUnitId uid) tids nextTid
                (startNs, starts') = case Map.lookup k starts of
                  Just s -> (s, Map.delete k starts)
                  Nothing -> (eventTimestamp ev, starts)
                durUs = toUs (eventTimestamp ev - startNs)
                evObj =
                  object
                    [ "name" .= unModuleName m
                    , "cat" .= ("module" :: Text)
                    , "ph" .= ("X" :: Text)
                    , "ts" .= toUs startNs
                    , "dur" .= durUs
                    , "pid" .= (1 :: Int)
                    , "tid" .= tid
                    ]
             in (starts', tids', nextTid', evObj : acc)
          PayloadDiagnostic mUid d ->
            let (tid, tids', nextTid') = getTid (maybe "buildr" unUnitId mUid) tids nextTid
                evObj =
                  object
                    [ "name" .= maybe "diagnostic" ghcCode (diagCode d)
                    , "cat" .= ("diagnostic" :: Text)
                    , "ph" .= ("i" :: Text)
                    , "s" .= ("t" :: Text)
                    , "ts" .= tsUs
                    , "pid" .= (1 :: Int)
                    , "tid" .= tid
                    , "args" .= object ["file" .= spanFile (diagSpan d)]
                    ]
             in (starts, tids', nextTid', evObj : acc)
          _ -> (starts, tids, nextTid, acc)

-- | Renders a concise Markdown build report suitable for @$GITHUB_STEP_SUMMARY@.
renderStepSummary :: BuildModel -> Int64 -> Text
renderStepSummary model wallNs =
  let counts = countModulesByStatus model
      getC k = Map.findWithDefault 0 k counts
      outcomeTxt = case bmOutcome model of
        Just BuildSuccess -> "SUCCESS"
        Just BuildFailed -> "FAILED"
        Just BuildCancelled -> "CANCELLED"
        Nothing -> if getC "failed" > 0 then "FAILED" else "INCOMPLETE"
      wallMs = max 0 (wallNs `div` 1_000_000)
      wallTxt
        | wallMs < 1000 = T.pack (show wallMs) <> " ms"
        | otherwise = T.pack (show (fromIntegral (round (fromIntegral wallMs / 100.0 :: Double) :: Int) / 10.0 :: Double)) <> " s"
      diags = reverse (bmDiagnosticRecords model)
      errs = [drPayload r | r <- diags, diagSeverity (drPayload r) == SeverityError]
      warns = [drPayload r | r <- diags, diagSeverity (drPayload r) == SeverityWarning]
      escapeMd :: Text -> Text
      escapeMd =
        T.replace "<" "&lt;"
          . T.replace ">" "&gt;"
          . T.replace "&" "&amp;"
          . T.replace "|" "\\|"
          . T.filter (\c -> c /= '\r' && c /= '\n' && not (isControl c))
      codeSpan :: Text -> Text
      codeSpan raw =
        let clean = T.filter (\c -> c /= '\r' && c /= '\n' && not (isControl c)) raw
            maxRun = maximumRun '`' clean
            fence = T.replicate (max 1 (maxRun + 1)) "`"
         in fence <> clean <> fence
      maximumRun ch = go 0 0
       where
        go best cur t = case T.uncons t of
          Nothing -> max best cur
          Just (c, rest)
            | c == ch -> go best (cur + 1) rest
            | otherwise -> go (max best cur) 0 rest
      fmtDiag d =
        let loc =
              if spanKnown (diagSpan d)
                then codeSpan (T.pack (spanFile (diagSpan d)) <> ":" <> T.pack (show (spanStartLine (diagSpan d))))
                else "`(no location)`"
            code = maybe "" (\c -> " [" <> ghcCode c <> "]") (diagCode d)
            first = case diagMessage d of
              (l : _) -> T.take 120 (escapeMd (T.strip (T.takeWhile (/= '\n') (T.strip l))))
              [] -> ""
         in "- " <> loc <> code <> " " <> first
      diagSection =
        if null errs
          then []
          else
            ["", "### Errors (" <> T.pack (show (length errs)) <> ")"]
              <> map fmtDiag (take 10 errs)
              <> [ "- ... and " <> T.pack (show (length errs - 10)) <> " more error(s)"
                 | length errs > 10
                 ]
      anomSection =
        if null (bmAnomalies model)
          then []
          else ["", "> **Protocol/output anomalies:** " <> T.pack (show (length (bmAnomalies model)))]
   in T.unlines $
        [ "## buildr Summary — " <> outcomeTxt
        , ""
        , "| Metric | Value |"
        , "| --- | --- |"
        , "| Wall time | " <> wallTxt <> " |"
        , "| Done | " <> T.pack (show (getC "done")) <> " |"
        , "| Failed | " <> T.pack (show (getC "failed")) <> " |"
        , "| Blocked | " <> T.pack (show (getC "blocked")) <> " |"
        , "| Skipped | " <> T.pack (show (getC "skipped")) <> " |"
        , "| Not reached | " <> T.pack (show (getC "not_reached")) <> " |"
        , "| Warnings | " <> T.pack (show (length warns)) <> " |"
        ]
          <> diagSection
          <> anomSection

-- | Supported shell completion targets.
data Shell
  = ShellBash
  | ShellZsh
  | ShellFish
  deriving stock (Eq, Ord, Show)

allShells :: [Shell]
allShells = [ShellBash, ShellZsh, ShellFish]

shellName :: Shell -> Text
shellName = \case
  ShellBash -> "bash"
  ShellZsh -> "zsh"
  ShellFish -> "fish"

parseShell :: Text -> Either Text Shell
parseShell raw = case T.toLower (T.strip raw) of
  "bash" -> Right ShellBash
  "zsh" -> Right ShellZsh
  "fish" -> Right ShellFish
  other -> Left ("Unknown shell: '" <> other <> "'. Expected one of: bash, zsh, fish.")

-- | Generates a standalone shell completion script for @buildr@.
renderShellCompletion :: Shell -> Text
renderShellCompletion = \case
  ShellBash ->
    T.unlines
      [ "_buildr_completions() {"
      , "  local cur prev words cword"
      , "  _init_completion || return"
      , "  if [[ $cword -eq 1 ]]; then"
      , "    COMPREPLY=( $(compgen -W \"build watch why replay timeline stats theme doctor completions help version\" -- \"$cur\") )"
      , "    return"
      , "  fi"
      , "  case \"${words[1]}\" in"
      , "    build)"
      , "      case \"$prev\" in"
      , "        --view) COMPREPLY=( $(compgen -W \"dashboard graph zen compact mosaic plain linear\" -- \"$cur\") ) ;; "
      , "        --errors) COMPREPLY=( $(compgen -W \"friendly classic\" -- \"$cur\") ) ;; "
      , "        *) COMPREPLY=( $(compgen -W \"--view --errors --keep-going --no-keep-going --explain-holes --no-explain-holes --json --record --sarif --chrome-trace --theme --no-color --summary --no-wait --help\" -- \"$cur\") ) ;; "
      , "      esac ;;"
      , "    replay)"
      , "      case \"$prev\" in"
      , "        --view) COMPREPLY=( $(compgen -W \"dashboard graph zen compact mosaic plain linear lanes\" -- \"$cur\") ) ;; "
      , "        *) COMPREPLY=( $(compgen -W \"--view --theme --no-color --speed --paused --final --sarif --chrome-trace --help\" -- \"$cur\") ) ;; "
      , "      esac ;;"
      , "    timeline)"
      , "      COMPREPLY=( $(compgen -W \"--width --theme --no-color --help\" -- \"$cur\") ) ;;"
      , "    completions)"
      , "      COMPREPLY=( $(compgen -W \"bash zsh fish\" -- \"$cur\") ) ;;"
      , "  esac"
      , "}"
      , "complete -F _buildr_completions buildr"
      ]
  ShellZsh ->
    T.unlines
      [ "#compdef buildr"
      , "_buildr() {"
      , "  local -a commands"
      , "  commands=("
      , "    'build:Compile Haskell targets with live rendering'"
      , "    'watch:Continuous rebuild on file modification'"
      , "    'why:Explain rebuild reasons and inspect interface diffs'"
      , "    'replay:Replay a recorded Event Protocol v1 trace'"
      , "    'timeline:Render a slot-by-time lane timeline'"
      , "    'stats:Display estimate accuracy and module metrics'"
      , "    'theme:Manage, preview, and verify themes'"
      , "    'doctor:Verify environment, compiler, and capabilities'"
      , "    'completions:Print shell completion script'"
      , "  )"
      , "  if (( CURRENT == 2 )); then"
      , "    _describe 'command' commands"
      , "    return"
      , "  fi"
      , "  case $words[2] in"
      , "    build) _arguments '--view[View mode]:mode:(dashboard graph zen compact mosaic plain linear)' '--errors[Error style]:style:(friendly classic)' '--keep-going' '--no-keep-going' '--explain-holes' '--no-explain-holes' '--json[JSONL sink]:file:_files' '--record[Trace file]:file:_files' '--sarif[SARIF output]:file:_files' '--chrome-trace[Perfetto trace]:file:_files' '--theme[Theme]:name:_files' '--no-color' '--summary' '--no-wait' ;; "
      , "    replay) _arguments '--view[View mode]:mode:(dashboard graph zen compact mosaic plain linear lanes)' '--theme[Theme]:name:_files' '--no-color' '--speed[Speed]:speed' '--paused' '--final' '--sarif[SARIF output]:file:_files' '--chrome-trace[Perfetto trace]:file:_files' ;; "
      , "    timeline) _arguments '--width[Columns]:cols' '--theme[Theme]:name:_files' '--no-color' ;; "
      , "    completions) _values 'shell' bash zsh fish ;; "
      , "  esac"
      , "}"
      , "_buildr \"$@\""
      ]
  ShellFish ->
    T.unlines
      [ "complete -c buildr -f -n '__fish_use_subcommand' -a 'build watch why replay timeline stats theme doctor completions help version'"
      , "complete -c buildr -n '__fish_seen_subcommand_from build' -l view -xa 'dashboard graph zen compact mosaic plain linear'"
      , "complete -c buildr -n '__fish_seen_subcommand_from build' -l errors -xa 'friendly classic'"
      , "complete -c buildr -n '__fish_seen_subcommand_from build' -l keep-going"
      , "complete -c buildr -n '__fish_seen_subcommand_from build' -l no-keep-going"
      , "complete -c buildr -n '__fish_seen_subcommand_from build' -l explain-holes"
      , "complete -c buildr -n '__fish_seen_subcommand_from build' -l no-explain-holes"
      , "complete -c buildr -n '__fish_seen_subcommand_from build' -l no-wait"
      , "complete -c buildr -n '__fish_seen_subcommand_from build' -l json -r"
      , "complete -c buildr -n '__fish_seen_subcommand_from build' -l record -r"
      , "complete -c buildr -n '__fish_seen_subcommand_from build replay' -l sarif -r"
      , "complete -c buildr -n '__fish_seen_subcommand_from build replay' -l chrome-trace -r"
      , "complete -c buildr -n '__fish_seen_subcommand_from build replay timeline' -l theme -r"
      , "complete -c buildr -n '__fish_seen_subcommand_from build replay timeline' -l no-color"
      , "complete -c buildr -n '__fish_seen_subcommand_from build' -l summary"
      , "complete -c buildr -n '__fish_seen_subcommand_from replay' -l view -xa 'dashboard graph zen compact mosaic plain linear lanes'"
      , "complete -c buildr -n '__fish_seen_subcommand_from replay' -l speed -r"
      , "complete -c buildr -n '__fish_seen_subcommand_from replay' -l final"
      , "complete -c buildr -n '__fish_seen_subcommand_from replay' -l paused"
      , "complete -c buildr -n '__fish_seen_subcommand_from timeline' -l width -r"
      , "complete -c buildr -n '__fish_seen_subcommand_from completions' -xa 'bash zsh fish'"
      ]
