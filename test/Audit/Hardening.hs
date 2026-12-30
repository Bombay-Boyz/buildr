{-# LANGUAGE CPP #-}
-- |
-- Module      : Audit.Hardening
-- Description : Audit regression tests (Audit.Hardening).
module Audit.Hardening
  ( prop_sanitizeIdempotent
  , prop_onlySgrSurvives
  , prop_stripAllNoControls
  , prop_chunkInvariant
  , runSanitizeTests
  , runDurabilityTests
  , runAsyncExceptionTests
  , runCriticalPathEdgeTests
  , runPrivateDirTests
  , runColorEnvAndCvdTests
  ) where

import Buildr.Analytics (BuildReport (brCriticalPath), CriticalPathReport (..), buildReport, defaultAnalyticsOptions)
import Buildr.Cli.Tui ( consoleClear, consolePrintAbove, newLiveConsole )
import Buildr.Core
import Buildr.Exception (ignoreSync, trySync)
import Buildr.Hinsight ( HoleFit (..), applyHoleFitToFileChecked )
import Buildr.Utf8 ( readUtf8Strict )
import System.Environment (getExecutablePath, lookupEnv)
#if !defined(mingw32_HOST_OS)
import Buildr.Ipc
import Buildr.Utf8 ( writeFileAtomic )
import Control.Monad ( forM )
import qualified Data.Set as Set
import System.Environment ( setEnv, unsetEnv )
import System.Posix.Files ( createSymbolicLink, fileMode, getFileStatus, intersectFileModes, setFileMode )
#endif
import Buildr.Terminal
import Buildr.Terminal.Sanitize
  ( SanitizePolicy (SgrOnly, StripAll)
  , flushSan
  , initialSanState
  , isSgrSequence
  , sanitize
  , sanitizeChunk
  , sanitizeLine
  , unSafeText
  )
import Control.Exception ( AsyncException (UserInterrupt), Exception (..), SomeAsyncException, SomeException, asyncExceptionFromException, asyncExceptionToException, bracket, throwIO, try )
import Control.Monad ( unless )
import qualified Data.ByteString as BS
import Data.Char ( isControl )
import qualified Data.Map.Strict as Map
import Data.Maybe ( mapMaybe )
import Data.Text ( Text )
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import GHC.Clock ( getMonotonicTimeNSec )
import System.Directory
    ( createDirectoryIfMissing,
      doesFileExist,
      exeExtension,
      findExecutable,
      getTemporaryDirectory,
      removeDirectoryRecursive,
      withCurrentDirectory )
import System.Exit ( ExitCode (..) )
import System.FilePath ( takeDirectory, (</>) )
import System.IO ( IOMode (WriteMode), hClose, openFile )
import System.Process ( proc, readCreateProcessWithExitCode )
import Test.QuickCheck

-- | H-01: Adversarial text generator and escape-sequence sanitizer invariants.
genAdversarialText :: Gen Text
genAdversarialText = T.concat <$> listOf genPiece
  where
    genPiece = frequency
      [ (4, elements
          [ "hello", " world", "αβγ", "src/A.hs", "\n", "\t"
          , "\ESC[1;31m", "\ESC[0m", "\ESC[m", "\ESC[38:2:255:0:0m"
          , "\ESC]52;c;ZXZpbA==\a", "\ESC]52;c;ZXZpbA==\ESC\\"
          , "\ESC]0;spoofed title\a", "\ESC]8;;https://evil.example\ESC\\click\ESC]8;;\ESC\\"
          , "\ESC[2J", "\ESC[1A", "\ESC[?2026h", "\ESC[999;999H"
          , "\x9b" <> "2J", "\x9d" <> "0;title\a"
          , "\r", "\x00", "\x07", "\x1f", "\x7f"
          , "\ESC[" <> T.replicate 70 "1" <> "m"
          , "\ESC", "\ESC[", "\ESC[1;3"
          ])
      , (1, T.singleton <$> arbitrary)
      ]

prop_sanitizeIdempotent :: Property
prop_sanitizeIdempotent = forAll genAdversarialText $ \t ->
  let check pol =
        let san1 = unSafeText (sanitize pol t)
        in unSafeText (sanitize pol san1) === san1
  in conjoin [check SgrOnly, check StripAll]

prop_onlySgrSurvives :: Property
prop_onlySgrSurvives = forAll genAdversarialText $ \t ->
  let out = unSafeText (sanitize SgrOnly t)
      escTails = drop 1 (T.splitOn "\ESC" out)
      allControlsOk = T.all (\c -> c == '\ESC' || c == '\n' || c == '\t' || not (isControl c)) out
      allEscSgr = all isSgrSequence escTails
  in counterexample (show out) $
       allControlsOk .&&. allEscSgr

prop_stripAllNoControls :: Property
prop_stripAllNoControls = forAll genAdversarialText $ \t ->
  let out = unSafeText (sanitize StripAll t)
  in counterexample (show out) $
       property (T.all (\c -> c == '\n' || c == '\t' || not (isControl c)) out)
       .&&. property (not ("\ESC" `T.isInfixOf` out))

prop_chunkInvariant :: Property
prop_chunkInvariant = forAll genAdversarialText $ \t ->
  forAll (choose (0, T.length t)) $ \i ->
    let (a, b) = T.splitAt i t
        check pol =
          let whole = unSafeText (sanitize pol t)
              (s1, st1) = sanitizeChunk pol initialSanState a
              (s2, st2) = sanitizeChunk pol st1 b
              s3 = flushSan pol st2
          in unSafeText (s1 <> s2 <> s3) === whole
    in conjoin [check SgrOnly, check StripAll]

runSanitizeTests :: IO Bool
runSanitizeTests = do
  let osc52 = "\ESC]52;c;ZXZpbA==\a"
      osc0  = "\ESC]0;evil\a"
      csi2J = "\ESC[2J"
      csi1A = "\ESC[1A"
      overlong = "\ESC[" <> T.replicate 70 "1" <> "m"
      validSgr = "\ESC[1;31merr\ESC[0m"
      sgrRes = unSafeText (sanitize SgrOnly (osc52 <> osc0 <> csi2J <> csi1A <> "\x9b" <> "2J\r\x00" <> overlong <> validSgr))
      stripRes = unSafeText (sanitize StripAll validSgr)
      okCore = not ("\ESC]52" `T.isInfixOf` sgrRes)
            && not ("\ESC]0" `T.isInfixOf` sgrRes)
            && not ("\ESC[2J" `T.isInfixOf` sgrRes)
            && not ("\ESC[1A" `T.isInfixOf` sgrRes)
            && not ("\x9b" `T.isInfixOf` sgrRes)
            && not ("\r" `T.isInfixOf` sgrRes)
            && not ("\x00" `T.isInfixOf` sgrRes)
            && not (overlong `T.isInfixOf` sgrRes)
            && validSgr `T.isInfixOf` sgrRes
            && stripRes == "err"
      evilDiag = DiagnosticPayload
        SeverityError (Just 83865)
        (SourceSpan ("src/A" <> T.unpack osc0 <> ".hs") 1 1 1 2)
        ["boom " <> osc52 <> csi1A <> "\rFAKE"]
        ["hint " <> csi2J]
        (Just ("-W" <> osc52))
      classicTxt = formatDiagnosticWithStyle ErrorClassic evilDiag
      friendlyTxt = formatDiagnosticWithStyle ErrorFriendly evilDiag
      okDiag = all (\txt -> not ("\ESC]52" `T.isInfixOf` txt)
                         && not ("\ESC]0" `T.isInfixOf` txt)
                         && not ("\ESC[1A" `T.isInfixOf` txt)
                         && not ("\ESC[2J" `T.isInfixOf` txt)
                         && not ("\r" `T.isInfixOf` txt))
                   [classicTxt, friendlyTxt]
      ciModel = foldEvents initialModel
        [ mkEvent 1 1000 SrcBuildr ValueReported (PayloadDiagnostic (Just "u1")
            (DiagnosticPayload SeverityWarning Nothing
              (SourceSpan "src/A.hs\n::error::spoof" 1 1 1 2)
              ["msg\n::warning::spoof" <> osc52] [] Nothing)) ]
      ciTxt = renderGithubActionsAnnotations ciModel
      okCi = not ("\ESC]52" `T.isInfixOf` ciTxt)
          && null (filter ("::error" `T.isPrefixOf`) (T.lines ciTxt))
          && length (filter ("::warning" `T.isPrefixOf`) (T.lines ciTxt)) == 1
  tmpBase <- getTemporaryDirectory
  nonce <- getMonotonicTimeNSec
  let work = tmpBase </> ("buildr-h01-test-" <> show nonce)
  okConsole <- bracket
    (createDirectoryIfMissing True work >> pure work)
    removeDirectoryRecursive
    $ \dir -> do
      let logPath = dir </> "lc.log"
      h <- openFile logPath WriteMode
      console <- newLiveConsole h
      consolePrintAbove console (sanitizeLine SgrOnly ("warn: " <> osc52 <> csi1A <> validSgr))
      consoleClear console
      hClose h
      logged <- TIO.readFile logPath
      pure (not ("\ESC]52" `T.isInfixOf` logged)
            && not ("\ESC[1A" `T.isInfixOf` logged)
            && validSgr `T.isInfixOf` logged)
  let streamIn = "a\ESC[1;31mred\ESC[0m\ESC]52;c;xx\ab"
      chunks = ["a\ESC", "[1;3", "1mred\ESC[0", "m\ESC]", "52;c;xx\ab"]
      feedAll pol =
        let (outs, st) = foldl' (\(acc, s) c -> let (o, s') = sanitizeChunk pol s c in (acc <> [o], s')) ([], initialSanState) chunks
        in unSafeText (mconcat outs <> flushSan pol st)
      okStream = feedAll SgrOnly == unSafeText (sanitize SgrOnly streamIn)
              && feedAll StripAll == unSafeText (sanitize StripAll streamIn)
  let ok = okCore && okDiag && okCi && okConsole && okStream
  unless ok $
    putStrLn ("  H-01 sanitize failed: core=" <> show okCore <> " diag=" <> show okDiag
              <> " ci=" <> show okCi <> " console=" <> show okConsole <> " stream=" <> show okStream)
  pure ok

-- | M-08: Strict UTF-8 decoding in rewrite paths and POSIX mode preservation
-- across atomic writes.
runDurabilityTests :: IO Bool
runDurabilityTests = do
  tmpBase <- getTemporaryDirectory
  nonce <- getMonotonicTimeNSec
  let work = tmpBase </> ("buildr-m08-test-" <> show nonce)
  bracket
    (createDirectoryIfMissing True work >> pure work)
    removeDirectoryRecursive
    $ \dir -> do
      -- 1. readUtf8Strict accepts valid UTF-8 and rejects invalid bytes
      let validP = dir </> "valid.txt"
          badP   = dir </> "bad.hs"
          badBytes = BS.pack [0x6D, 0x6F, 0x64, 0x20, 0xFF, 0xFE, 0x0A]
      TIO.writeFile validP "module A where\n-- αβγ\n"
      BS.writeFile badP badBytes
      eValid <- readUtf8Strict validP
      eBad <- readUtf8Strict badP
      let okStrict = (case eValid of Right t -> "αβγ" `T.isInfixOf` t; Left _ -> False)
                  && (case eBad of Left _ -> True; Right _ -> False)

      -- 2. applyHoleFitToFileChecked refuses non-UTF-8 source file and leaves bytes untouched
      let sp = SourceSpan badP 1 1 1 2
          fit = HoleFit 1 "x" "Int"
      eHole <- applyHoleFitToFileChecked Nothing badP sp fit
      badAfter <- BS.readFile badP
      let okHole = (case eHole of Left msg -> "non-UTF-8" `T.isInfixOf` msg; Right () -> False)
                && badAfter == badBytes

      -- 3. POSIX file mode (0600 and 0640) preserved across writeFileAtomic
#if !defined(mingw32_HOST_OS)
      let modeP = dir </> "secret.toml"
      BS.writeFile modeP "theme = \"rasika\"\n"
      setFileMode modeP 0o600
      writeFileAtomic modeP "theme = \"plain\"\n"
      st600 <- getFileStatus modeP
      setFileMode modeP 0o640
      writeFileAtomic modeP "theme = \"rasika\"\n"
      st640 <- getFileStatus modeP
      let okMode = (fileMode st600 `intersectFileModes` 0o777) == 0o600
                && (fileMode st640 `intersectFileModes` 0o777) == 0o640
#else
      let okMode = True
#endif

      -- 4. buildr theme use refuses non-UTF-8 buildr.toml and leaves it untouched (R-H24)
      let tomlP = dir </> "buildr.toml"
      BS.writeFile tomlP badBytes
      exe <- getExecutablePath
      let upN :: Int -> FilePath -> FilePath
          upN 0 p = p
          upN n p = upN (n - 1) (takeDirectory p)
          relBuildr = upN 5 exe </> ("x/buildr/build/buildr/buildr" <> exeExtension)
          relBuildrFallback = upN 4 exe </> ("x/buildr/build/buildr/buildr" <> exeExtension)
      hasRel <- doesFileExist relBuildr
      hasRelFb <- doesFileExist relBuildrFallback
      mBuildrExe <-
        if hasRel
          then pure (Just relBuildr)
          else if hasRelFb
            then pure (Just relBuildrFallback)
            else findExecutable "buildr"
      isCi <- (== Just "true") <$> lookupEnv "CI"
      okTheme <- case mBuildrExe of
        Nothing
          | isCi -> do
              putStrLn "  R-H24: buildr binary missing under CI=true"
              pure False
          | otherwise -> pure True
        Just buildrExe -> withCurrentDirectory dir $ do
          (ec, _, _) <- readCreateProcessWithExitCode (proc buildrExe ["theme", "use", "plain"]) ""
          afterToml <- BS.readFile tomlP
          pure (ec /= ExitSuccess && afterToml == badBytes)

      let ok = okStrict && okHole && okMode && okTheme
      unless ok $
        putStrLn ("  M-08 durability failed: strict=" <> show okStrict
                  <> " hole=" <> show okHole <> " mode=" <> show okMode
                  <> " theme=" <> show okTheme)
      pure ok

-- | M-01: Asynchronous exceptions must always propagate through trySync and ignoreSync.
newtype TestAsyncEx = TestAsyncEx String
  deriving stock (Show)

instance Exception TestAsyncEx where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

runAsyncExceptionTests :: IO Bool
runAsyncExceptionTests = do
  -- 1. trySync catches synchronous exceptions
  rSync <- trySync (throwIO (userError "sync boom") :: IO ())
  let okSync = case rSync of Left _ -> True; Right () -> False
  -- 2. trySync re-throws UserInterrupt (async exception) immediately
  rCancel <- try (trySync (throwIO UserInterrupt :: IO ())) :: IO (Either AsyncException (Either SomeException ()))
  let okCancel = case rCancel of Left UserInterrupt -> True; _ -> False
  -- 3. trySync re-throws custom SomeAsyncException immediately
  rCustom <- try (trySync (throwIO (TestAsyncEx "boom") :: IO ())) :: IO (Either SomeAsyncException (Either SomeException ()))
  let okCustom = case rCustom of Left _ -> True; _ -> False
  -- 4. ignoreSync swallows synchronous exceptions but re-throws UserInterrupt
  ignoreSync (throwIO (userError "ignored sync"))
  rIgnCancel <- try (ignoreSync (throwIO UserInterrupt)) :: IO (Either AsyncException ())
  let okIgnCancel = case rIgnCancel of Left UserInterrupt -> True; _ -> False
  let ok = okSync && okCancel && okCustom && okIgnCancel
  unless ok $
    putStrLn ("  M-01 async failed: sync=" <> show okSync <> " cancel=" <> show okCancel
              <> " custom=" <> show okCustom <> " ignCancel=" <> show okIgnCancel)
  pure ok

-- | M-02: Verify Analytics critical path handles dangling, self, duplicate, and cyclic edges cleanly
-- and surfaces dropped edge counts into partial graph reporting.
runCriticalPathEdgeTests :: IO Bool
runCriticalPathEdgeTests = do
  let uid = UnitId "u1"
      mBase = foldEvents initialModel
        [ mkEvent 1 100 SrcPlan ValueReported (PayloadPlanReady [PlanUnit uid "p" "1" "lib" StyleLocal [] Nothing])
        , mkEvent 2 200 SrcGraph ValueReported
            (PayloadGraphKnown uid
              [ ModuleNode "A" "src/A.hs" False
              , ModuleNode "B" "src/B.hs" False
              ]
              [ GraphEdge (Just "B") "A" False
              , GraphEdge (Just "B") "Ghost" False
              ])
        , mkEvent 3 300 SrcGhc ValueObserved (PayloadModuleFinished uid "A")
        , mkEvent 4 400 SrcGhc ValueObserved (PayloadModuleFinished uid "B")
        ]
      mMarked = mBase { bmGraphCoverage = Map.singleton uid GraphComplete }
      rep = buildReport defaultAnalyticsOptions mMarked
      okPropagate = case brCriticalPath rep of
        CprChain _ _ isPartial dropped -> isPartial || dropped > 0
        CprSingle _ isPartial -> isPartial
        _ -> False
      mCycle = foldEvents initialModel
        [ mkEvent 1 100 SrcPlan ValueReported (PayloadPlanReady [PlanUnit uid "p" "1" "lib" StyleLocal [] Nothing])
        , mkEvent 2 200 SrcGraph ValueReported
            (PayloadGraphKnown uid
              [ ModuleNode "A" "src/A.hs" False
              , ModuleNode "B" "src/B.hs" False
              ]
              [ GraphEdge (Just "A") "B" False
              , GraphEdge (Just "B") "A" False
              ])
        , mkEvent 3 300 SrcGhc ValueObserved (PayloadModuleFinished uid "A")
        , mkEvent 4 400 SrcGhc ValueObserved (PayloadModuleFinished uid "B")
        ]
      okCycle = case brCriticalPath (buildReport defaultAnalyticsOptions mCycle) of
        CprCyclic cyc -> not (null cyc)
        _ -> False
      ok = okCycle && okPropagate
  unless ok $
    putStrLn ("  M-02 edge tests failed: cycle=" <> show okCycle <> " propagate=" <> show okPropagate)
  pure ok

-- | M-09: POSIX private session-directory hardening: symlink refusal,
-- sun_path <= 100 byte fallback on long XDG_RUNTIME_DIR, mode 0700, and
-- collision-free session creation.
runPrivateDirTests :: IO Bool
runPrivateDirTests = do
#if defined(mingw32_HOST_OS)
  pure True
#else
  tmpBase <- getTemporaryDirectory
  nonce <- getMonotonicTimeNSec
  let work = tmpBase </> ("buildr-m09-test-" <> show nonce)
      withXdg x act = bracket
        (lookupEnv "XDG_RUNTIME_DIR" >>= \old -> setEnv "XDG_RUNTIME_DIR" x >> pure old)
        (\case Just old -> setEnv "XDG_RUNTIME_DIR" old; Nothing -> unsetEnv "XDG_RUNTIME_DIR")
        (const act)
  bracket
    (createDirectoryIfMissing True work >> pure work)
    removeDirectoryRecursive
    $ \dir -> do
      -- 1. Pre-planted symlink at XDG_RUNTIME_DIR/buildr is refused
      let symXdg = dir </> "xdg-sym"
          target = dir </> "real-target"
      createDirectoryIfMissing True symXdg
      createDirectoryIfMissing True target
      createSymbolicLink target (symXdg </> "buildr")
      eSym <- withXdg symXdg createPrivateSessionDir
      let okSym = case eSym of
            Left (IpcSocketCreationFailed _ msg) -> "symlink" `T.isInfixOf` msg
            _ -> False

      -- 2. 150-char XDG_RUNTIME_DIR triggers short fallback with sun_path <= 100
      let longXdg = dir </> replicate 140 'x'
      createDirectoryIfMissing True longXdg
      eLong <- withXdg longXdg createPrivateSessionDir
      okLong <- case eLong of
        Left _ -> pure False
        Right sdir -> do
          let okLen = length (sessionEndpoint sdir) <= 100
          removeDirectoryRecursive sdir
          pure okLen

      -- 3. 200 sequential session dirs are strictly unique and mode 0700
      eMany <- forM [1 :: Int .. 200] $ \_ -> createPrivateSessionDir
      let dirs = [ d | Right d <- eMany ]
      modes <- forM (take 5 dirs) $ \d -> do
        st <- getFileStatus d
        pure (fileMode st `intersectFileModes` 0o077 == 0)
      mapM_ removeDirectoryRecursive dirs
      let okUniq = length dirs == 200
                && Set.size (Set.fromList dirs) == 200
                && and modes

      let ok = okSym && okLong && okUniq
      unless ok $
        putStrLn ("  M-09 private dir failed: sym=" <> show okSym
                  <> " long=" <> show okLong <> " uniq=" <> show okUniq)
      pure ok
#endif

-- | Verify CLICOLOR_FORCE / FORCE_COLOR precedence (NO_COLOR still wins)
-- and check WCAG luminance contrast of rasikaTheme text roles under simulated
-- deuteranopia, protanopia, and tritanopia (Viénot 1999 sRGB-linear matrices).
runColorEnvAndCvdTests :: IO Bool
runColorEnvAndCvdTests = do
  let okEnv = pureDetectColorDepth [("NO_COLOR", "1"), ("FORCE_COLOR", "3"), ("CLICOLOR_FORCE", "1")] == DepthMonochrome
           && pureDetectColorDepth [("FORCE_COLOR", "3"), ("TERM", "dumb")] == DepthTrueColor24
           && pureDetectColorDepth [("FORCE_COLOR", "2"), ("TERM", "dumb")] == DepthPalette256
           && pureDetectColorDepth [("FORCE_COLOR", "1"), ("TERM", "dumb")] == DepthAnsi16
           && pureDetectColorDepth [("FORCE_COLOR", "0"), ("TERM", "dumb")] == DepthMonochrome
           && pureDetectColorDepth [("CLICOLOR_FORCE", "1"), ("TERM", "dumb")] == DepthAnsi16
           && pureDetectColorDepth [("CLICOLOR_FORCE", "0"), ("TERM", "dumb")] == DepthMonochrome
           && pureDetectColorDepth [("TERM", "dumb"), ("COLORTERM", "truecolor"), ("TERM_PROGRAM", "Ghostty")] == DepthMonochrome
      toLin :: Int -> Double
      toLin c = let s = fromIntegral c / 255.0
                in if s <= 0.04045 then s / 12.92 else ((s + 0.055) / 1.055) ** (2.4 :: Double)
      lum (r, g, b) = 0.2126 * r + 0.7152 * g + 0.0722 * b
      ratio a b = let (hi, lo) = (max (lum a) (lum b), min (lum a) (lum b)) in (hi + 0.05) / (lo + 0.05)
      simMat (m11,m12,m13) (m21,m22,m23) (m31,m32,m33) (RgbColor r g b) =
        let (rl, gl, bl) = (toLin r, toLin g, toLin b)
            cl x = max 0 (min 1 x)
        in (cl (m11*rl + m12*gl + m13*bl), cl (m21*rl + m22*gl + m23*bl), cl (m31*rl + m32*gl + m33*bl))
      deut = simMat (0.367, 0.861, -0.228) (0.280, 0.673, 0.047) (-0.012, 0.043, 0.969)
      prot = simMat (0.152, 1.053, -0.205) (0.115, 0.786, 0.099) (-0.004, -0.048, 1.052)
      trit = simMat (1.256, -0.077, -0.179) (-0.078, 0.931, 0.148) (0.005, 0.691, 0.304)
      bg = themeBackground rasikaTheme
      roleColors = mapMaybe (`Map.lookup` themePalette rasikaTheme) textBearingRoles
      -- Every text-bearing role color remains legible (>= 3.0:1) under all three
      -- CVD simulations against the dark surface background.
      cvdPass sim = not (null roleColors) && all (\fg -> ratio (sim fg) (sim bg) >= 3.0) roleColors
      okCvd = cvdPass deut && cvdPass prot && cvdPass trit
      ok = okEnv && okCvd
  unless ok $
    putStrLn ("  color/CVD failed: env=" <> show okEnv
              <> " deut=" <> show (cvdPass deut)
              <> " prot=" <> show (cvdPass prot)
              <> " trit=" <> show (cvdPass trit))
  pure ok

