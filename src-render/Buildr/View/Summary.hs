-- |
-- Module      : Buildr.View.Summary
-- Description : Build summary block, critical path, diagnostic digest, and no-op line.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.View.Summary
  ( renderSummaryBlock
  , renderSummaryBlockThemed
  , renderSummaryBlockWithCaps
  , computeHeaviestModule
  , computeSlowestModule
  , computeCriticalPath
  , computeWeightedCriticalPath
  , diagnosticDigest
  , isNoOpBuild
  , renderNoOpLine
  ) where

import Buildr.Caps (TerminalCaps (tcGlyphSet), defaultCaps)
import Buildr.Dashboard.Projection (Topo (topoOrder, topoPreds), mkTopo)
import Buildr.Event
  ( BuildOutcome (..)
  , DiagnosticPayload (..)
  , DiagnosticSeverity (..)
  , ModuleName (..)
  , PackageName (..)
  , SourceSpan (spanFile)
  , UnitId (..)
  , spanLocation
  )
import Buildr.Grammar (asciiFor, defaultBarWidth, renderSegmentedBarWithSet)
import Buildr.Model
  ( BuildModel (bmAnomalies, bmDiagnostics, bmStoreLogs, bmUnitDeps, bmUnits)
  , ModuleInfo (miDependencies, miName, miPhases, miStatus, miUnit)
  , ModuleStatus (..)
  , UnitInfo (uiId, uiModules, uiPackage, uiStatus)
  , UnitStatus (UnitStopped)
  , bmOutcome
  , countModulesByStatus
  , isModuleDone
  , transitiveDependents
  )
import Buildr.Terminal.Sanitize (SanitizePolicy (StripAll), sanitize, sanitizeLine, unSafeText)
import Buildr.Theme (SemanticRole (..), Theme, rasikaTheme)
import Buildr.View.Common (formatBytes, formatDurationMs, paintBoldWithCaps)
import Data.Int (Int64)
import Data.Map.Strict qualified as Map
  ( elems
  , empty
  , findWithDefault
  , fromList
  , fromListWith
  , insert
  , lookup
  , member
  , size
  , toList
  )
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq (..))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set (empty, fromList, insert, member, size, toList, unions)
import Data.Text (Text)
import Data.Text qualified as T
  ( intercalate
  , isPrefixOf
  , isSuffixOf
  , justifyRight
  , null
  , pack
  , replace
  , strip
  , take
  , takeWhile
  , unlines
  )

maxBy :: (a -> a -> Ordering) -> [a] -> Maybe a
maxBy _ [] = Nothing
maxBy cmp (x0 : xs) = Just (foldl' (\best x -> if cmp x best == GT then x else best) x0 xs)

-- | Finds the module with the highest memory allocation, returning its name, allocation, and dominant phase.
computeHeaviestModule :: BuildModel -> Maybe (Text, Int64, Text)
computeHeaviestModule model =
  let allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
      doneMods = [m | m <- allMods, isModuleDone m]
      extractAlloc m =
        let phases = Map.toList (miPhases m)
            totalAlloc = case miStatus m of ModDone _ a -> a; _ -> 0
            domPhase = case maxBy (\(_, (_, a1)) (_, (_, a2)) -> compare a1 a2) phases of
              Just (ph, _) -> ph
              Nothing -> "compile"
         in (unModuleName (miName m), totalAlloc, domPhase)
   in maxBy (\(_, a1, _) (_, a2, _) -> compare a1 a2) (map extractAlloc doneMods)

-- | Finds the module that took the longest time to compile.
computeSlowestModule :: BuildModel -> Maybe (Text, Int64)
computeSlowestModule model =
  let allMods = concatMap (Map.elems . uiModules) (Map.elems (bmUnits model))
      doneDurations = [(unModuleName (miName m), d) | m <- allMods, ModDone d _ <- [miStatus m]]
   in maxBy (\(_, d1) (_, d2) -> compare d1 d2) doneDurations

-- | A no-op build (vision B3): it succeeded, GHC compiled no module, and
-- there was no diagnostic. Then the full summary has nothing to say and a
-- single line is printed instead (unless @--summary@ is given).
isNoOpBuild :: BuildModel -> Bool
isNoOpBuild m =
  bmOutcome m == Just BuildSuccess
    && null (bmDiagnostics m)
    && all (\mi -> miStatus mi == ModPending) [mi | u <- Map.elems (bmUnits m), mi <- Map.elems (uiModules u)]

-- | @buildr: up to date · 40 modules · 0.05s@, plus @· was failing@ when
-- the previous build of this project failed. The module count is the number
-- of local modules buildr knows; it is left out when no module graph exists.
renderNoOpLine :: TerminalCaps -> Bool -> BuildModel -> Int64 -> Text
renderNoOpLine caps prevFailed m wallNs =
  let nMods = sum [Map.size (uiModules u) | u <- Map.elems (bmUnits m)]
      parts =
        ["buildr: up to date"]
          <> [T.pack (show nMods) <> (if nMods == 1 then " module" else " modules") | nMods > 0]
          <> [formatDurationMs (max 0 (wallNs `div` 1000000))]
          <> ["was failing" | prevFailed]
   in asciiFor (tcGlyphSet caps) (T.intercalate " · " parts) <> "\n"

-- | Grouped view of the build's diagnostics. Errors are
-- grouped by file with their GHC codes and how many modules each file's
-- module blocks, so the root cause stands out from the cascade; the first
-- error GHC reported is named as the place to start. Warnings are grouped by
-- code. The raw GHC text is not replaced: it is printed above the summary
-- and kept in the recorded trace.
diagnosticDigest :: BuildModel -> [Text]
diagnosticDigest model =
  let san = unSafeText . sanitize StripAll
      sanLine = unSafeText . sanitizeLine StripAll
      diags = reverse (bmDiagnostics model) -- arrival order
      errs = [d | d <- diags, diagSeverity d == SeverityError]
      warns = [d | d <- diags, diagSeverity d == SeverityWarning]
      file d = if null (spanFile (diagSpan d)) then "(no source location)" else sanLine (T.pack (spanFile (diagSpan d)))
      code d = maybe "no code" (\c -> "GHC-" <> T.justifyRight 5 '0' (T.pack (show c))) (diagCode d)
      firstLine d = case diagMessage d of
        (l : _) -> sanLine (T.strip (T.takeWhile (/= '\n') (T.strip l)))
        [] -> ""
      tally xs = Map.toList (Map.fromListWith (+) [(x, 1 :: Int) | x <- xs])
      codes ds = T.intercalate ", " [c <> (if n > 1 then " ×" <> T.pack (show n) else "") | (c, n) <- tally (map code ds)]
      mods = [mi | u <- Map.elems (bmUnits model), mi <- Map.elems (uiModules u)]
      moduleOf f =
        [ miName mi
        | mi <- mods
        , let stem = T.replace "." "/" (unModuleName (miName mi))
        , any (`T.isSuffixOf` f) [stem <> ".hs", stem <> ".lhs", stem <> ".hs-boot"]
        ]
      -- O(V + E) reverse-dependency map over unfinished modules (R-M26).
      rdepsUnfinished =
        Map.fromListWith
          (<>)
          [ (dep, [miName mi])
          | mi <- mods
          , not (isModuleDone mi)
          , dep <- Set.toList (miDependencies mi)
          ]
      blockedBy mn =
        let go seen Empty = seen
            go seen (t :<| ts) =
              let new = [x | x <- Map.findWithDefault [] t rdepsUnfinished, x /= mn, not (Set.member x seen)]
               in go (foldl' (flip Set.insert) seen new) (ts Seq.>< Seq.fromList new)
         in Set.size (go Set.empty (Seq.singleton mn))
      byFile = Map.toList (Map.fromListWith (flip (<>)) [(file d, [d]) | d <- errs])
      -- other packages left unbuilt because the unit owning this file failed
      unitOf f =
        [ miUnit mi
        | mi <- mods
        , let stem = T.replace "." "/" (unModuleName (miName mi))
        , any (`T.isSuffixOf` f) [stem <> ".hs", stem <> ".lhs", stem <> ".hs-boot"]
        ]
      downstream f =
        let us = Set.unions [transitiveDependents (bmUnitDeps model) uid | uid <- unitOf f]
            hit = [u | u <- Map.elems (bmUnits model), Set.member (uiId u) us, uiStatus u == UnitStopped]
         in (length hit, sum [length [() | mi <- Map.elems (uiModules u), miStatus mi == ModNotReached] | u <- hit])
      plural n one many = T.pack (show n) <> " " <> (if n == 1 then one else many)
      fileLine (f, ds) =
        let blocks = sum (map blockedBy (moduleOf f))
            (nPk, nMods) = downstream f
            parts =
              [plural blocks "module" "modules" <> (if nPk > 0 then " here" else "") | blocks > 0]
                <> [plural nMods "module" "modules" <> " in " <> plural nPk (if blocks > 0 then "other package" else "package") (if blocks > 0 then "other packages" else "packages") | nPk > 0]
         in "  "
              <> f
              <> "  "
              <> T.pack (show (length ds))
              <> (if length ds == 1 then " error" else " errors")
              <> " ("
              <> codes ds
              <> ")"
              <> (if null parts then "" else " → blocks " <> T.intercalate " and " parts)
      sp d = sanLine (spanLocation (diagSpan d))
      warnByCode = ["  " <> c <> flagOf c <> "  ×" <> T.pack (show n) | (c, n) <- tally (map code warns)]
      flagOf c = case [f | d <- warns, code d == c, Just f <- [diagFlag d]] of
        (f : _) -> " (" <> sanLine f <> ")"
        [] -> ""
      errorBlock = case errs of
        [] -> []
        (e1 : _) ->
          [ "Errors: "
              <> T.pack (show (length errs))
              <> " in "
              <> T.pack (show (length byFile))
              <> (if length byFile == 1 then " file" else " files")
          ]
            <> map fileLine byFile
            <> ["  Fix first: " <> sp e1 <> " [" <> code e1 <> "] " <> T.take 100 (san (firstLine e1))]
      warnBlock = case warns of
        [] -> []
        _ -> ("Warnings: " <> T.pack (show (length warns))) : take 8 warnByCode
   in errorBlock <> warnBlock

-- | The weighted critical path: the dependency chain with the largest total
-- of /measured/ compile time, root first.
--
-- Weights are only what GHC reported: a module that was not compiled in this
-- build (up to date, blocked, not reached) contributes 0 ms. There is no
-- estimate (previously 1000 ms per unfinished module, which invented time).
--
-- Longest path in a DAG by dynamic programming over a topological order:
-- O((V + E) log V) via 'Buildr.Dashboard.Projection.mkTopo'. Nodes are
-- (unit, module), so equally named modules in different units do not merge.
-- Cyclic graphs return @([], 0)@ rather than inventing a topological order.
computeWeightedCriticalPath :: BuildModel -> ([Text], Int64)
computeWeightedCriticalPath model =
  let nodes = [((uiId u, miName m), m) | u <- Map.elems (bmUnits model), m <- Map.elems (uiModules u)]
      nodeMap = Map.fromList nodes
      weight m = case miStatus m of
        ModDone ms _ -> max 0 ms
        _ -> 0
      depsOf (uid, _) m = [k | d <- Set.toList (miDependencies m), let k = (uid, d), Map.member k nodeMap]
      rawEdges = [(d, k) | (k, m) <- nodes, d <- depsOf k m]
   in case mkTopo (map fst nodes) rawEdges of
        Left _cyclic -> ([], 0)
        Right topo ->
          let step acc k = case Map.lookup k nodeMap of
                Nothing -> acc
                Just m ->
                  let cands = [(t, Just d) | d <- Map.findWithDefault [] k (topoPreds topo), Just (t, _) <- [Map.lookup d acc]]
                      (pre, from) = fromMaybe (0, Nothing) (maxBy (\(t1, _) (t2, _) -> compare t1 t2) cands)
                   in Map.insert k (pre + weight m, from) acc
              best = foldl' step Map.empty (topoOrder topo)
              walk k acc = case Map.lookup k best of
                Just (_, Just p) -> walk p (k : acc)
                _ -> k : acc
           in case maxBy (\(_, (t1, _)) (_, (t2, _)) -> compare t1 t2) (Map.toList best) of
                Nothing -> ([], 0)
                Just (endK, (total, _)) ->
                  (map (unModuleName . snd) (walk endK []), total)

-- | Approximates the critical path (longest chain by module count and dependencies).
computeCriticalPath :: BuildModel -> [Text]
computeCriticalPath model = fst (computeWeightedCriticalPath model)

-- | Canonical Summary Block using default Rasika theme.
-- Always printed at the end of a build run in all views except Zen.
renderSummaryBlock :: BuildModel -> Int64 -> Text
renderSummaryBlock = renderSummaryBlockThemed rasikaTheme

-- | Canonical Summary Block with an explicit theme.
renderSummaryBlockThemed :: Theme -> BuildModel -> Int64 -> Text
renderSummaryBlockThemed = renderSummaryBlockWithCaps defaultCaps

-- | Canonical Summary Block with an explicit theme and capabilities.
renderSummaryBlockWithCaps :: TerminalCaps -> Theme -> BuildModel -> Int64 -> Text
renderSummaryBlockWithCaps caps theme model wallTimeNs =
  asciiFor (tcGlyphSet caps) $
    let wallMs = wallTimeNs `div` 1000000
        counts = countModulesByStatus model
        doneCount = Map.findWithDefault 0 "done" counts
        skippedCount = Map.findWithDefault 0 "skipped" counts
        failedCount = Map.findWithDefault 0 "failed" counts
        blockedCount = Map.findWithDefault 0 "blocked" counts
        notReached = Map.findWithDefault 0 "not_reached" counts

        outcomeLabel = case bmOutcome model of
          Just BuildSuccess -> "SUCCESS"
          Just BuildFailed -> "FAILED"
          Just BuildCancelled -> "CANCELLED"
          Nothing -> if failedCount > 0 then "FAILED" else "SUCCESS"

        outcomeRole = case bmOutcome model of
          Just BuildSuccess -> RoleStateDone
          Just BuildFailed -> RoleStateFailed
          Just BuildCancelled -> RoleStateOverrun
          Nothing -> if failedCount > 0 then RoleStateFailed else RoleStateDone

        styledOutcome = paintBoldWithCaps caps theme outcomeRole outcomeLabel

        totalMods = doneCount + skippedCount + failedCount + blockedCount + notReached
        countsTail =
          T.pack (show doneCount)
            <> " done, "
            <> T.pack (show skippedCount)
            <> " skipped, "
            <> T.pack (show failedCount)
            <> " failed, "
            <> T.pack (show blockedCount)
            <> " blocked, "
            <> T.pack (show notReached)
            <> " not reached"
        isFailureLike = failedCount > 0 || blockedCount > 0 || bmOutcome model == Just BuildFailed
        -- On failure/blocked summaries keep the segmented bar with a
        -- single trailing count label and spend the freed line directly on the
        -- first actionable error instead of repeating error totals.
        countsLine
          | isFailureLike =
              renderSegmentedBarWithSet (tcGlyphSet caps) defaultBarWidth doneCount blockedCount totalMods
                <> " "
                <> countsTail
          | otherwise = "Modules: " <> countsTail
        digestLines = diagnosticDigest model
        (firstErrLines, restDigest)
          | isFailureLike =
              case [l | l <- digestLines, "  Fix first: " `T.isPrefixOf` l] of
                (fe : _) ->
                  ( ["First error: " <> T.strip (T.replace "  Fix first: " "" fe)]
                  , [l | l <- digestLines, not ("Errors: " `T.isPrefixOf` l), l /= fe]
                  )
                [] -> ([], digestLines)
          | otherwise = ([], digestLines)

        heaviestInfo = case computeHeaviestModule model of
          Just (name, alloc, phase) ->
            "Heaviest module: " <> name <> " (" <> formatBytes alloc <> " in " <> phase <> ")"
          Nothing -> "Heaviest module: none recorded"

        slowestInfo = case computeSlowestModule model of
          Just (name, dur) ->
            "Slowest module:  " <> name <> " (" <> formatDurationMs dur <> ")"
          Nothing -> "Slowest module:  none recorded"

        (critPath, critDur) = computeWeightedCriticalPath model
        critPathLine =
          if null critPath || critDur <= 0 -- nothing measured: no line
            then ""
            else
              "Critical path:   "
                <> T.intercalate " -> " (take 6 critPath)
                <> (if length critPath > 6 then " -> ..." else "")
                <> " ["
                <> formatDurationMs critDur
                <> "]"

        -- cabal targets are package names; a unit id (or synthetic "unknown-unit") is not a valid target
        failedUnits =
          [ uiPackage u
          | u <- Map.elems (bmUnits model)
          , let p = unPackageName (uiPackage u)
          , not (T.null p)
          , p /= "unknown-unit"
          , any isModFailed (Map.elems (uiModules u))
          ]
        nubOrdText = Set.toList . Set.fromList
        isModFailed m = case miStatus m of
          ModFailed _ -> True
          _ -> False

        nextStep = case bmOutcome model of
          Just BuildCancelled ->
            "Build was cancelled before completion."
          Just BuildFailed ->
            if not (null failedUnits)
              then "Next steps: Run 'buildr build " <> T.intercalate " " (take 3 (nubOrdText (map unPackageName failedUnits))) <> " --keep-going' to rebuild failed targets."
              else "Next steps: Run 'buildr build --keep-going' or check compiler diagnostics above."
          _ ->
            if failedCount > 0
              then
                if not (null failedUnits)
                  then "Next steps: Run 'buildr build " <> T.intercalate " " (take 3 (nubOrdText (map unPackageName failedUnits))) <> " --keep-going' to rebuild failed targets."
                  else "Next steps: Run 'buildr build --keep-going' or check compiler diagnostics above."
              else "Build completed cleanly."

        storeLogSections =
          let san = unSafeText . sanitizeLine StripAll
              formatStoreLog (pkg, (path, logLines)) =
                let hdr = "--- Cabal Store Failure Log: " <> san (unUnitId pkg) <> " (" <> san (T.pack path) <> ") [last " <> T.pack (show (length logLines)) <> " lines] ---"
                    body =
                      if null logLines
                        then "  See log file above for compilation failure details."
                        else T.unlines (map san logLines)
                 in hdr <> "\n" <> body
           in case Map.toList (bmStoreLogs model) of
                [] -> []
                logs ->
                  [ "--------------------------------------------------------------------------------"
                  , T.intercalate "\n" (map formatStoreLog logs)
                  ]
     in T.unlines
          ( [ "================================================================================"
            , "=== buildr Outcome: " <> styledOutcome <> " (Wall time: " <> formatDurationMs wallMs <> ") ==="
            , "================================================================================"
            , countsLine
            ]
              <> firstErrLines
              <> [ heaviestInfo
                 , slowestInfo
                 ]
              <> [critPathLine | not (T.null critPathLine)]
              <> [ "Anomalies:       " <> T.pack (show (length (bmAnomalies model))) <> " (check --record trace / buildr doctor)"
                 | not (null (bmAnomalies model))
                 ]
              <> restDigest
              <> [nextStep]
              <> storeLogSections
              <> ["================================================================================"]
          )
