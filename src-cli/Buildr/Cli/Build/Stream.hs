-- |
-- Module      : Buildr.Cli.Build.Stream
-- Description : Output routing, Cabal stdout/stderr streaming, and IPC event sinks.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Cli.Build.Stream
  ( OutputPlan (..)
  , makeOutputPlan
  , withOptionalTraceSink
  , forwardStderr
  , readCabalStdout
  , readCabalStdoutWithMeta
  , lookupModule
  , onIpcEvent
  , onIpcEventWithConsole
  ) where

import Buildr.Cli.Toolchain (HistoryCtx (hcCabalVersion, hcGhcVersion, hcJobs, hcOptLevel, hcProject))
import Buildr.Cli.Tui (LiveConsole, consolePrintAbove)
import Buildr.Event
  ( DiagnosticPayload (diagHints, diagMessage, diagSpan)
  , Event (eventPayload)
  , EventPayload (PayloadDiagnostic, PayloadModuleFinished, PayloadOpaque, PayloadUnitCompleted, PayloadUnitFailed, PayloadUnitStarted)
  , EventSource (SrcCabal)
  , ModuleName (unModuleName)
  , PackageName (unPackageName)
  , PlanUnit (puComponent, puId, puPackage, puVersion)
  , SourceSpan (spanFile)
  , UnitId (unUnitId)
  , ValueKind (ValueObserved)
  , mkEvent
  , parseCabalLifecycleLine
  )
import Buildr.Grammar (GlyphSet, ViewMode (ViewPlain), asciiFor)
import Buildr.Hinsight (HoleFit (hfExpr, hfIndex, hfType), parseHoleFits)
import Buildr.History (HistoryCache, HistoryKey (HistoryKey), insertTiming)
import Buildr.Model
  ( BuildModel (bmUnits)
  , ModuleInfo (miHasReportedFinish, miStatus)
  , ModuleStatus (ModDone)
  , UnitInfo (uiModules)
  , applyEvent
  )
import Buildr.Terminal.Sanitize (SanitizePolicy, sanitize, sanitizeLine, unSafeText)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_)
import Control.Monad (unless, when)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map (elems, lookup)
import Data.Text (Text)
import Data.Text qualified as T (dropAround, isPrefixOf, null, pack, strip, unlines, words)
import Data.Text.IO qualified as TIO (hGetLine, hPutStrLn)
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import System.IO
  ( BufferMode (LineBuffering)
  , Handle
  , IOMode (WriteMode)
  , hFlush
  , hIsEOF
  , hSetBuffering
  , stderr
  , stdout
  , withBinaryFile
  )

-- | Output routing plan computed once per build invocation.
-- When @--json -@ is active, live TUI is disabled and all human-facing output
-- (diagnostics, summaries, comparisons, cancellation, errors) routes to
-- 'stderr' so 'stdout' remains strictly Event Protocol v1 JSONL.
data OutputPlan = OutputPlan
  { opJsonStdout :: !Bool
  , opHumanHandle :: !Handle
  , opLiveTui :: !Bool
  }
  deriving stock (Eq, Show)

-- | Purely computes how JSONL events, human diagnostics/summaries, and the
-- live TUI frame are routed for the given @--json@ sink, 'ViewMode', and
-- @stdout@ TTY status.
makeOutputPlan :: Maybe FilePath -> ViewMode -> Bool -> OutputPlan
makeOutputPlan jsonSink mode stdoutIsTty =
  let isJsonStdout = jsonSink == Just "-"
      canLive = stdoutIsTty && not isJsonStdout && mode /= ViewPlain
   in OutputPlan
        { opJsonStdout = isJsonStdout
        , opHumanHandle = if isJsonStdout then stderr else stdout
        , opLiveTui = canLive
        }

-- | Opens an optional trace/JSON sink once in 'WriteMode' (or reuses 'stdout'
-- when @allowStdout@ is 'True' and the path is @\"-\"@) so each build emits a
-- single self-contained stream with @seq = 1..N@.
withOptionalTraceSink :: Bool -> Maybe FilePath -> (Maybe Handle -> IO a) -> IO a
withOptionalTraceSink _ Nothing action = action Nothing
withOptionalTraceSink True (Just "-") action = action (Just stdout)
withOptionalTraceSink _ (Just path) action = do
  createDirectoryIfMissing True (takeDirectory path)
  withBinaryFile path WriteMode $ \h -> do
    hSetBuffering h LineBuffering
    action (Just h)

-- | Copies cabal/GHC stderr to the terminal above the live frame, line by line.
forwardStderr :: SanitizePolicy -> (Text -> Text) -> LiveConsole -> Handle -> IO ()
forwardStderr sanPol toTerm console h = do
  eof <- hIsEOF h
  unless eof $ do
    line <- TIO.hGetLine h
    consolePrintAbove console (sanitizeLine sanPol (toTerm line))
    forwardStderr sanPol toTerm console h

-- | Extracts a component hint from Cabal lifecycle output (e.g. @lib@,
-- @exe:foo@, @test:bar@) so multi-component package names resolve cleanly.
cabalComponentHint :: Text -> Maybe Text
cabalComponentHint rawLine =
  let unquote = T.dropAround (\c -> c == '\'' || c == '"')
      hasPrefix p t = p `T.isPrefixOf` t
   in case T.words (T.strip rawLine) of
        ("Building" : "library" : "for" : _) -> Just "lib"
        ("Building" : "library" : sub : "for" : _) -> Just ("lib:" <> unquote sub)
        ("Building" : "foreign" : "library" : fl : "for" : _) -> Just ("flib:" <> unquote fl)
        ("Building" : "executable" : exe : "for" : _) -> Just ("exe:" <> unquote exe)
        ("Building" : "test" : "suite" : tst : "for" : _) -> Just ("test:" <> unquote tst)
        ("Building" : "benchmark" : bn : "for" : _) -> Just ("bench:" <> unquote bn)
        ("Failed" : "to" : "build" : tgt : _)
          | any (`hasPrefix` tgt) ["lib:", "exe:", "test:", "bench:", "flib:"] -> Just tgt
          | otherwise -> Just "lib"
        ("cabal:" : "Failed" : "to" : "build" : tgt : _)
          | any (`hasPrefix` tgt) ["lib:", "exe:", "test:", "bench:", "flib:"] -> Just tgt
          | otherwise -> Just "lib"
        _ -> Nothing

-- | Resolves an ambiguous @pkg-ver@ unit reference using a component hint and
-- plan metadata. Leaves the payload untouched when already unique or unknown.
disambiguateLifecyclePayload :: Map UnitId PlanUnit -> Text -> EventPayload -> EventPayload
disambiguateLifecyclePayload meta rawLine payload =
  case cabalComponentHint rawLine of
    Nothing -> payload
    Just compHint ->
      let resolve uid =
            let raw = unUnitId uid
                matches =
                  [ puId pu
                  | pu <- Map.elems meta
                  , unPackageName (puPackage pu) <> "-" <> puVersion pu == raw
                      || unPackageName (puPackage pu) == raw
                  , puComponent pu == compHint
                  ]
             in case matches of
                  [exact] -> exact
                  _ -> uid
       in case payload of
            PayloadUnitStarted u -> PayloadUnitStarted (resolve u)
            PayloadUnitCompleted u ec -> PayloadUnitCompleted (resolve u) ec
            PayloadUnitFailed u ec lp -> PayloadUnitFailed (resolve u) ec lp
            other -> other

-- | Concurrently reads Cabal stdout, streaming to console in plain view and updating lifecycle state.
-- When @nonTtyNoteRef@ is @Just ref@, Cabal's bare @"Up to date"@ line is held back
-- (so Vision B3 no-op builds stay a single line) and the non-TTY fallback note is
-- emitted once to @stderr@ on the first substantive output line.
readCabalStdout :: SanitizePolicy -> Handle -> (Event -> IO ()) -> Handle -> ViewMode -> Maybe (IORef Bool) -> IO ()
readCabalStdout = readCabalStdoutWithMeta Nothing

-- | Variant of 'readCabalStdout' that consults plan metadata to disambiguate
-- multi-component Cabal lifecycle lines (e.g. @single-demo-0.1.0.0@).
readCabalStdoutWithMeta :: Maybe (IORef (Map UnitId PlanUnit)) -> SanitizePolicy -> Handle -> (Event -> IO ()) -> Handle -> ViewMode -> Maybe (IORef Bool) -> IO ()
readCabalStdoutWithMeta mMetaRef sanPol humanH handler hOut viewMode nonTtyNoteRef = do
  eof <- hIsEOF hOut
  unless eof $ do
    line <- TIO.hGetLine hOut
    let safeLine = unSafeText (sanitizeLine sanPol line)
    when (viewMode == ViewPlain) $ case nonTtyNoteRef of
      Nothing -> do
        TIO.hPutStrLn humanH safeLine
        hFlush humanH
      Just ref
        | T.null (T.strip line) || T.strip line == "Up to date" -> pure ()
        | otherwise -> do
            noted <- readIORef ref
            unless noted $ do
              writeIORef ref True
              TIO.hPutStrLn stderr "buildr: stdout is not a TTY; falling back to --view plain"
              hFlush stderr
            TIO.hPutStrLn humanH safeLine
            hFlush humanH
    case parseCabalLifecycleLine line of
      Just rawPayload -> do
        payload <- case mMetaRef of
          Just ref -> do
            meta <- readIORef ref
            pure (disambiguateLifecyclePayload meta line rawPayload)
          Nothing -> pure rawPayload
        nowNs <- getMonotonicTimeNSec
        let ev = mkEvent 0 (fromIntegral nowNs :: Int64) SrcCabal ValueObserved payload
        handler ev
      Nothing
        | viewMode /= ViewPlain
        , not (T.null (T.strip line))
        , T.strip line /= "Up to date" -> do
            nowNs <- getMonotonicTimeNSec
            let ev = mkEvent 0 (fromIntegral nowNs :: Int64) SrcCabal ValueObserved (PayloadOpaque Nothing "stdout" [safeLine] "cabal-stdout")
            handler ev
        | otherwise -> pure ()
    readCabalStdoutWithMeta mMetaRef sanPol humanH handler hOut viewMode nonTtyNoteRef

lookupModule :: UnitId -> ModuleName -> BuildModel -> Maybe ModuleStatus
lookupModule uid modName m =
  let inUnit u = miStatus <$> Map.lookup modName (uiModules u)
   in case Map.lookup uid (bmUnits m) >>= inUnit of
        Just st -> Just st
        Nothing -> case [st | u <- Map.elems (bmUnits m), Just st <- [inUnit u]] of
          [st] -> Just st
          _ -> Nothing

-- | Event sink routing typed-hole suggestions through 'LiveConsole' with
-- glyph-tier ASCII transliteration so live TUI frames are never corrupted.
onIpcEventWithConsole :: SanitizePolicy -> LiveConsole -> GlyphSet -> HistoryCtx -> MVar BuildModel -> MVar HistoryCache -> (Event -> IO ()) -> Bool -> Event -> IO ()
onIpcEventWithConsole sanPol console glyphs hctx modelVar cacheVar record explainHoles ev = do
  (wasFinished, m') <- modifyMVar modelVar $ \m -> do
    let prevFin = case eventPayload ev of
          PayloadModuleFinished uid modName -> moduleAlreadyFinished uid modName m
          _ -> False
        n = applyEvent m ev
    -- Record inside the modelVar lock before terminal I/O so trace order matches model order (R-M08).
    record ev
    pure (n, (prevFin, n))
  case eventPayload ev of
    PayloadModuleFinished uid modName | not wasFinished ->
      case lookupModule uid modName m' of
        Just (ModDone ms alloc) -> do
          let key = HistoryKey (hcProject hctx) (unUnitId uid) (unModuleName modName) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) (hcJobs hctx)
          modifyMVar_ cacheVar (pure . insertTiming key ms alloc)
        _ -> pure ()
    PayloadDiagnostic _ diag | explainHoles -> do
      let fits = parseHoleFits (diagMessage diag <> diagHints diag)
      unless (null fits) $ do
        let block =
              T.unlines $
                ("  [Typed-hole suggestions for " <> T.pack (spanFile (diagSpan diag)) <> ":]")
                  : ["    [" <> T.pack (show (hfIndex f)) <> "] " <> hfExpr f <> " :: " <> hfType f | f <- fits]
        consolePrintAbove console (sanitize sanPol (asciiFor glyphs block))
    _ -> pure ()

-- | Event sink processing incoming wrapper messages over Unix domain socket.
onIpcEvent :: SanitizePolicy -> Handle -> HistoryCtx -> MVar BuildModel -> MVar HistoryCache -> (Event -> IO ()) -> Bool -> Event -> IO ()
onIpcEvent sanPol humanH hctx modelVar cacheVar record explainHoles ev = do
  (wasFinished, m') <- modifyMVar modelVar $ \m -> do
    let prevFin = case eventPayload ev of
          PayloadModuleFinished uid modName -> moduleAlreadyFinished uid modName m
          _ -> False
        n = applyEvent m ev
    record ev
    pure (n, (prevFin, n))
  case eventPayload ev of
    PayloadModuleFinished uid modName | not wasFinished ->
      -- Record the duration/allocation once on first reported finish (D1).
      case lookupModule uid modName m' of
        Just (ModDone ms alloc) -> do
          let key = HistoryKey (hcProject hctx) (unUnitId uid) (unModuleName modName) (hcGhcVersion hctx) (hcCabalVersion hctx) (hcOptLevel hctx) (hcJobs hctx)
          modifyMVar_ cacheVar (pure . insertTiming key ms alloc)
        _ -> pure ()
    PayloadDiagnostic _ diag | explainHoles -> do
      let fits = parseHoleFits (diagMessage diag <> diagHints diag)
      unless (null fits) $ do
        let san = unSafeText . sanitizeLine sanPol
        TIO.hPutStrLn humanH ("\n  [Typed-hole suggestions for " <> san (T.pack (spanFile (diagSpan diag))) <> ":]")
        mapM_ (\f -> TIO.hPutStrLn humanH ("    [" <> T.pack (show (hfIndex f)) <> "] " <> san (hfExpr f) <> " :: " <> san (hfType f))) fits
        hFlush humanH
    _ -> pure ()

moduleAlreadyFinished :: UnitId -> ModuleName -> BuildModel -> Bool
moduleAlreadyFinished uid modName m =
  let inUnit u = miHasReportedFinish <$> Map.lookup modName (uiModules u)
   in case Map.lookup uid (bmUnits m) >>= inUnit of
        Just b -> b
        Nothing -> case [b | u <- Map.elems (bmUnits m), Just b <- [inUnit u]] of
          [b] -> b
          _ -> False
