-- |
-- Module      : Main
-- Description : Transparent GHC compiler wrapper (buildr-ghc).
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Transparent compiler wrapper:
--   * Passes through informational queries untouched.
--   * Appends JSON diagnostics and timing dumps to real compilation passes.
--   * Reads GHC's stdout: each @[k of n] Compiling M@ line becomes a
--     ModuleStarted for the real module M, and each @-ddump-timings@ result
--     @Phase [M]: alloc=… time=…@ becomes a ModulePhase for M. The timing dump
--     is consumed, never shown; every other line is forwarded unchanged.
--   * A module is reported finished at its first @WriteIface@ phase and again
--     (with final totals) when GHC exits successfully. GHC invocations that
--     compile no module (probes, linking) produce no module events at all.
--   * One IPC connection per wrapper process, events numbered 1, 2, 3, …
--     (see 'Buildr.Ipc' ordering policy).
module Main (main) where

import Buildr.Event
  ( DumpJoin
  , ErrorStyle (..)
  , EventPayload (..)
  , EventSource (..)
  , ModuleName (..)
  , UnitId (..)
  , ValueKind (..)
  , flushDumpJoin
  , mkEvent
  , parseTimingLineUs
  , stepDumpJoin
  )
import Buildr.Exception (tryIO)
import Buildr.Ghc.Output
  ( GhcOutput (..)
  , GhcOutputStream (GhcStreamStderr, GhcStreamStdout)
  , classifyGhcLine
  , unrecognisedClassTag
  )
import Buildr.Grammar
  ( GlyphSet
  , asciiFor
  , pureDetectGlyphSet
  )
import Buildr.Ipc
  ( IpcClient
  , closeIpcClient
  , openIpcClient
  , sendIpcClient
  )
import Buildr.Render.Diagnostic (formatDiagnosticWithStyle)
import Buildr.Terminal
  ( configureLocaleSafeIO
  , pureDetectColorDepth
  , tolerantInput
  )
import Buildr.Terminal.Sanitize
  ( SanitizePolicy (SgrOnly, StripAll)
  , sanitize
  , sanitizeLine
  , unSafeText
  )
import Buildr.Theme (ColorDepth (DepthMonochrome))
import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, readMVar, withMVar)
import Control.Exception (bracket, finally, onException)
import Control.Monad (forM_, unless, void, when)
import Data.Char (isSpace)
import Data.Int (Int64)
import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTimeNSec)
import System.Directory (canonicalizePath, findExecutable)
import System.Environment (getArgs, getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (dropExtension, isPathSeparator, normalise)
import System.IO (Handle, hClose, hFlush, hIsEOF, stderr, stdout)
import System.Process (CreateProcess (..), StdStream (..), createProcess, proc, terminateProcess, waitForProcess)

-- | Query flags that must never receive extra compilation flags or interference.
isQueryFlag :: String -> Bool
isQueryFlag arg =
  arg
    `elem` [ "--info"
           , "--numeric-version"
           , "--supported-languages"
           , "--supported-extensions"
           , "--print-libdir"
           , "--print-project-version"
           , "--print-global-package-db"
           , "--help"
           , "-h"
           , "-?"
           , "--show-iface"
           , "-V"
           , "--version"
           ]

-- | Determines if an argument list represents a query call rather than a compile call.
isQueryInvocation :: [String] -> Bool
isQueryInvocation = any isQueryFlag

-- | Tokenizes a GHC @\@response-file@ supporting single quotes, double quotes,
-- backslash escapes, and whitespace separation.
tokenizeResponseFile :: String -> [String]
tokenizeResponseFile = go . dropWhile isSpace
 where
  go [] = []
  go s =
    let (tok, rest) = readTok [] s
     in tok : go (dropWhile isSpace rest)
  readTok acc [] = (reverse acc, [])
  readTok acc (c : cs)
    | isSpace c = (reverse acc, cs)
    | c == '\'' = readSingle acc cs
    | c == '"' = readDouble acc cs
    | c == '\\' = case cs of
        (x : xs) -> readTok (x : acc) xs
        [] -> (reverse acc, [])
    | otherwise = readTok (c : acc) cs
  readSingle acc [] = (reverse acc, [])
  readSingle acc ('\'' : cs) = readTok acc cs
  readSingle acc (c : cs) = readSingle (c : acc) cs
  readDouble acc [] = (reverse acc, [])
  readDouble acc ('"' : cs) = readTok acc cs
  readDouble acc ('\\' : x : xs) = readDouble (x : acc) xs
  readDouble acc (c : cs) = readDouble (c : acc) cs

findUnitId :: [String] -> Maybe UnitId
findUnitId = \case
  [] -> Nothing
  ("-this-unit-id" : uid : _) | not (null uid) -> Just (UnitId (T.pack uid))
  (arg : rest)
    | Just uid <- stripPrefix "-this-unit-id=" arg
    , not (null uid) ->
        Just (UnitId (T.pack uid))
    | otherwise -> findUnitId rest

-- | Extracts @-this-unit-id@, expanding Cabal @\@response-file@ arguments
-- (bounded depth, tolerating missing/unreadable files).
extractUnitIdWithResp :: [String] -> IO UnitId
extractUnitIdWithResp args =
  case findUnitId args of
    Just uid -> pure uid
    Nothing -> fromMaybe "unknown-unit" <$> go (4 :: Int) args
 where
  go _ [] = pure Nothing
  go depth (arg : rest)
    | depth > 0
    , '@' : path <- arg
    , not (null path) = do
        eTxt <- tryIO (readFile path)
        case eTxt of
          Left _ -> go depth rest
          Right txt -> do
            let toks = tokenizeResponseFile txt
            m <- case findUnitId toks of
              Just uid -> pure (Just uid)
              Nothing -> go (depth - 1) toks
            maybe (go depth rest) (pure . Just) m
    | otherwise = go depth rest

-- | Wraps GHC invocation transparently, sending IPC events if BUILDR_SOCKET is set.
main :: IO ()
main = do
  configureLocaleSafeIO
  args <- getArgs
  if isQueryInvocation args
    then runGhc args
    else do
      passthrough <- lookupEnv "BUILDR_GHC_PASSTHROUGH"
      socketEnv <- lookupEnv "BUILDR_SOCKET"
      whyMode <- lookupEnv "BUILDR_WHY"
      case (passthrough, socketEnv) of
        -- Capability-probe fallback: run real GHC unmodified.
        (Just "1", _) -> runGhc args
        -- No IPC socket configured: invoke real GHC completely unmodified.
        (_, Nothing) -> runGhc args
        (_, Just sockPath) -> do
          eClient <- openIpcClient sockPath
          case eClient of
            -- buildr is not listening: behave exactly like plain ghc.
            Left _ -> runGhc args
            Right client -> do
              let extraFlags =
                    [ "-fdiagnostics-as-json"
                    , "-ddump-timings"
                    ]
                      <> ["-ddump-hi-diffs" | whyMode == Just "1"]
              env <- getEnvironment
              let glyphs = pureDetectGlyphSet env
                  sanPol = if pureDetectColorDepth env == DepthMonochrome then StripAll else SgrOnly
              styleEnv <- lookupEnv "BUILDR_ERROR_STYLE"
              let style = if styleEnv == Just "friendly" then ErrorFriendly else ErrorClassic
              uid <- extractUnitIdWithResp args
              code <- bracket (pure client) closeIpcClient $ \c ->
                runGhcObserved c glyphs sanPol style uid args extraFlags
              exitWith code

-- | Resolves the underlying real GHC executable, preferring @BUILDR_REAL_GHC@
-- and refusing self-recursion if the resolved path equals this wrapper (R-H02).
resolveRealGhc :: IO FilePath
resolveRealGhc = do
  selfExe <- canonicalizePath =<< getExecutablePath
  m <- lookupEnv "BUILDR_REAL_GHC"
  cand <- case m of
    Just p | not (null p) -> pure p
    _ -> do
      mFound <- findExecutable "ghc"
      pure (fromMaybe "ghc" mFound)
  mResolved <- findExecutable cand
  case mResolved of
    Just r -> do
      canon <- canonicalizePath r
      if canon == selfExe
        then ioError (userError ("buildr-ghc: real ghc resolves to wrapper itself (" <> canon <> "); refusing recursive invocation"))
        else pure canon
    Nothing -> pure cand

-- | Executes real GHC directly.
runGhc :: [String] -> IO ()
runGhc args = do
  realGhc <- resolveRealGhc
  (_, _, _, ph) <- createProcess (proc realGhc args)
  code <- waitForProcess ph
  exitWith code

-- | Per-invocation module bookkeeping: started, and finished (reported).
data Progress = Progress
  { pgStarted :: ![ModuleName]
  -- ^ in start order
  , pgFinished :: !(Set ModuleName)
  , pgByStem :: !(Map FilePath ModuleName)
  -- ^ object-path stem -> module. GHC names some phases (WriteIface) by
  --   the interface /file/ (@…/A.hi@, @…/A.dyn_hi@) rather than the module.
  }

-- | Resolves the bracketed name of a timing line to a module.
resolveModule :: Progress -> Text -> Maybe ModuleName
resolveModule p name
  | T.any isPathSeparator name || ".hi" `T.isSuffixOf` name || "_hi" `T.isSuffixOf` name =
      Map.lookup (dropExtension (normalise (T.unpack name))) (pgByStem p)
  | otherwise = Just (ModuleName name)

-- | Runs GHC with stdout and stderr piped, translating both into events.
-- Prepends @extraFlags@ before @userArgs@ so explicit user flags win (R-M09),
-- and manages reader workers with 'withAsync' and handle cleanup (R-H10).
runGhcObserved :: IpcClient -> GlyphSet -> SanitizePolicy -> ErrorStyle -> UnitId -> [String] -> [String] -> IO ExitCode
runGhcObserved client glyphs sanPol style unitId userArgs extraFlags = do
  realGhc <- resolveRealGhc
  handles <-
    createProcess
      (proc realGhc (extraFlags <> userArgs))
        { std_in = Inherit
        , std_out = CreatePipe
        , std_err = CreatePipe
        }
  case handles of
    (_, Just hOut, Just hErr, ph) ->
      ( do
          mapM_ tolerantInput [hOut, hErr]
          progress <- newMVar (Progress [] Set.empty Map.empty)
          ioLock <- newMVar ()
          withAsync (readStdout ioLock hOut progress Nothing) $ \outWorker ->
            withAsync (readStderr ioLock hErr Nothing) $ \errWorker -> do
              code <- waitForProcess ph `onException` terminateProcess ph
              wait outWorker
              wait errWorker
              Progress started finished _ <- readMVar progress
              case code of
                ExitSuccess ->
                  forM_ [m | m <- reverse started, not (Set.member m finished)] (emit ValueReported . PayloadModuleFinished unitId)
                ExitFailure c ->
                  unless (null started) $ emit ValueObserved (PayloadUnitFailed unitId c Nothing)
              pure code
      )
        `finally` (hClose hOut >> hClose hErr)
    (_, _, _, ph) -> do
      TIO.hPutStrLn stderr "buildr-ghc: failed to open stdout/stderr pipes to ghc"
      hFlush stderr
      waitForProcess ph
 where
  emit :: ValueKind -> EventPayload -> IO ()
  emit vk payload = do
    nowNs <- getMonotonicTimeNSec
    void (sendIpcClient client (mkEvent 0 (fromIntegral nowNs :: Int64) SrcGhc vk payload))

  -- Multi-line dump entries are joined first (only when the dump is ours).
  readStdout :: MVar () -> Handle -> MVar Progress -> DumpJoin -> IO ()
  readStdout ioLock h progress pending = do
    eof <- hIsEOF h
    if eof
      then mapM_ (handleOut ioLock progress) (flushDumpJoin pending)
      else do
        raw <- TIO.hGetLine h
        let (pending', complete) = if ownDump then stepDumpJoin pending raw else (Nothing, Just raw)
        mapM_ (handleOut ioLock progress) complete
        readStdout ioLock h progress pending'

  putOut :: MVar () -> Text -> IO ()
  putOut ioLock txt = withMVar ioLock $ \_ -> TIO.putStrLn txt >> hFlush stdout

  handleOut :: MVar () -> MVar Progress -> Text -> IO ()
  handleOut ioLock progress line =
    let sanOut = unSafeText (sanitizeLine sanPol line)
     in case classifyGhcLine GhcStreamStdout line of
          OutCompiling k n m src obj reason -> do
            putOut ioLock sanOut
            modifyMVar
              progress
              ( \p ->
                  pure
                    ( p
                        { pgStarted = m : pgStarted p
                        , pgByStem =
                            if null obj
                              then pgByStem p
                              else Map.insert (dropExtension obj) m (pgByStem p)
                        }
                    , ()
                    )
              )
            emit ValueObserved (PayloadModuleStarted unitId m k n src obj reason)
          OutTiming (Just name) phase ms alloc -> do
            unless ownDump (putOut ioLock sanOut)
            p0 <- readMVar progress
            case resolveModule p0 name of
              Nothing -> pure () -- names a file we never saw compiled: not attributable
              Just m -> do
                let mUs = (\(_, _, us, _) -> us) <$> parseTimingLineUs line
                emit ValueReported (PayloadModulePhase unitId m phase ms alloc mUs)
                firstIface <- modifyMVar progress $ \p ->
                  if phase == "WriteIface" && not (Set.member m (pgFinished p))
                    then pure (p{pgFinished = Set.insert m (pgFinished p)}, True)
                    else pure (p, False)
                when firstIface (emit ValueReported (PayloadModuleFinished unitId m))
          OutTiming Nothing _ _ _ | ownDump -> pure () -- link/assembler timings: not attributable to a module
          OutDumpNoise | ownDump -> pure ()
          OutUnrecognised kind raw -> do
            emit ValueObserved (PayloadOpaque (Just (unUnitId unitId)) "stdout" [raw] (unrecognisedClassTag kind))
            -- Always forward unrecognised stdout lines verbatim for wrapper transparency (R-H10).
            putOut ioLock sanOut
          OutProse prose
            | Just rest <- T.stripPrefix "Linking " (T.stripStart prose) -> do
                let target = T.stripEnd (T.dropWhileEnd (== '.') rest)
                unless (T.null target) $
                  emit ValueObserved (PayloadLinking (unUnitId unitId) target)
                putOut ioLock sanOut
          _ -> putOut ioLock sanOut -- everything else, or a dump the user asked for

  -- The timing dump is ours to hide only if the user did not ask for it
  -- (their own -ddump-timings or -v2 and above).
  ownDump = not (any (`elem` ["-ddump-timings", "-v2", "-v3", "-v4", "-v5"]) userArgs)

  readStderr :: MVar () -> Handle -> DumpJoin -> IO ()
  readStderr ioLock h pending = do
    eof <- hIsEOF h
    if eof
      then mapM_ (handleErr ioLock) (flushDumpJoin pending)
      else do
        raw <- TIO.hGetLine h
        let (pending', complete) = if ownDump then stepDumpJoin pending raw else (Nothing, Just raw)
        mapM_ (handleErr ioLock) complete
        readStderr ioLock h pending'

  handleErr :: MVar () -> Text -> IO ()
  handleErr ioLock line =
    case classifyGhcLine GhcStreamStderr line of
      OutDiagnostic diag -> do
        emit ValueReported (PayloadDiagnostic (Just unitId) diag)
        withMVar ioLock $ \_ -> do
          TIO.hPutStr stderr (unSafeText (sanitize sanPol (asciiFor glyphs (formatDiagnosticWithStyle style diag))))
          hFlush stderr
      OutDumpNoise | ownDump -> pure ()
      OutTiming{} | ownDump -> pure ()
      OutUnrecognised kind raw -> do
        emit ValueObserved (PayloadOpaque (Just (unUnitId unitId)) "stderr" [raw] (unrecognisedClassTag kind))
        withMVar ioLock $ \_ -> TIO.hPutStrLn stderr (unSafeText (sanitizeLine sanPol line)) >> hFlush stderr
      _ -> withMVar ioLock $ \_ -> TIO.hPutStrLn stderr (unSafeText (sanitizeLine sanPol line)) >> hFlush stderr
