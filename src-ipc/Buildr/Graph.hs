-- |
-- Module      : Buildr.Graph
-- Description : Upfront module dependency discovery, import parsing, and topological sorting.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Pure module graph analysis and dependency ordering adhering to:
--   * Named published algorithm: Kahn's algorithm (1962) for topological order (Standard 4.2).
--   * Upfront dependency frontier discovery (§8.2, §10, §14).
--   * Totality: 100% stack-safe and free of partial indexing or exceptions (Standard 1.1).
module Buildr.Graph
  ( -- * Pure Parsing & Dependency Analysis
    stripHaskellComments
  , preprocessLhs
  , parseModuleHeader
  , parseImports
  , kahnTopologicalSort
  , kahnTopologicalSortChecked

    -- * Upfront Graph Discovery
  , GraphScanResult (..)
  , discoverSourceFiles
  , discoverSourceFilesReport
  , discoverUnitGraph
  , discoverUnitGraphReport
  ) where

import Buildr.Event (GraphEdge (..), ModuleName (..), ModuleNode (..))
import Buildr.Exception (trySync)
import Buildr.Utf8 (readUtf8File)
import Data.Either (lefts, rights)
import Data.List (isSuffixOf, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))

-- | Extracts Bird-style literate Haskell code lines (@> ...@), dropping prose.
preprocessLhs :: Text -> Text
preprocessLhs content =
  T.unlines [T.drop 1 l | l <- T.lines content, ">" `T.isPrefixOf` l]

-- | Strips line comments (@--@) and nested multiline block comments (@{- ... -}@),
-- preserving compiler pragmas (@{-# ... #-}@) so @{-# SOURCE #-}@ survives (audit F-09).
stripHaskellComments :: Text -> Text
stripHaskellComments = T.pack . go 0 False . T.unpack
 where
  go :: Int -> Bool -> String -> String
  go _ _ [] = []
  -- Pragma start outside block comments: preserve verbatim until #-}
  go 0 False ('{' : '-' : '#' : rest) = '{' : '-' : '#' : copyPragma rest
  -- Nested block comment start
  go d False ('{' : '-' : rest) = ' ' : go (d + 1) False rest
  -- Block comment end
  go d False ('-' : '}' : rest)
    | d > 0 = ' ' : go (d - 1) False rest
  -- Inside block comment
  go d False (c : rest)
    | d > 0 = (if c == '\n' then '\n' else ' ') : go d False rest
  -- Line comment outside strings
  go 0 False ('-' : '-' : rest)
    | isLineComment rest = '\n' : go 0 False (dropWhile (/= '\n') rest)
  -- Escaped char inside string literal
  go 0 True ('\\' : c : rest) = '\\' : c : go 0 True rest
  go 0 True ('"' : rest) = '"' : go 0 False rest
  go 0 False ('"' : rest) = '"' : go 0 True rest
  go d inStr (c : rest) = c : go d inStr rest

  copyPragma [] = []
  copyPragma ('#' : '-' : '}' : rest) = '#' : '-' : '}' : go 0 False rest
  copyPragma (c : rest) = c : copyPragma rest

  isLineComment [] = True
  isLineComment (c : _) = c `notElem` ("!#$%&*+./<=>?@\\^|-~" :: String)

-- | Purely extracts the module name declared in a Haskell source file header.
-- Returns 'Nothing' if the file is an anonymous Main or unparseable.
parseModuleHeader :: Text -> Maybe Text
parseModuleHeader content =
  let ls = map T.strip (T.lines (stripHaskellComments content))
      findMod = \case
        [] -> Nothing
        (l : rest)
          | "module " `T.isPrefixOf` l ->
              let afterMod = T.drop 7 l
                  name = T.takeWhile (\c -> c /= '(' && c /= ' ' && c /= '\t' && c /= '\n') (T.strip afterMod)
               in if T.null name then Nothing else Just name
          | otherwise -> findMod rest
   in findMod ls

-- | Purely extracts imported module names and whether each import is a source import ({-# SOURCE #-}).
-- Handles multiline block comments (via 'stripHaskellComments'), @{-# SOURCE #-}@,
-- pre- and post-@qualified@, and package-qualified imports (@import "pkg" Mod@).
parseImports :: Text -> [(Text, Bool)]
parseImports content =
  let ls = map T.strip (T.lines (stripHaskellComments content))
      isImportLine l = "import " `T.isPrefixOf` l
      stripSource t =
        if "{-# SOURCE #-}" `T.isPrefixOf` t
          then (True, T.stripStart (T.drop 14 t))
          else (False, t)
      stripQualified t =
        if "qualified " `T.isPrefixOf` t
          then T.stripStart (T.drop 10 t)
          else t
      stripPkg t =
        if "\"" `T.isPrefixOf` t
          then
            let (_, after) = T.breakOn "\"" (T.drop 1 t)
             in T.stripStart (T.drop 1 after)
          else t
      extractImport l =
        let rest0 = T.stripStart (T.drop 7 l)
            (isSrc1, rest1) = stripSource rest0
            rest2 = stripQualified rest1
            (isSrc2, rest3) = stripSource rest2
            rest4 = stripPkg rest3
            modName = T.takeWhile (\c -> c /= '(' && c /= ' ' && c /= '\t') rest4
         in if T.null modName then Nothing else Just (modName, isSrc1 || isSrc2)
   in mapMaybe extractImport (filter isImportLine ls)

-- | Implements Kahn's algorithm (1962) returning @Left cycleNodes@ when the
-- non-@SOURCE@ dependency graph contains a cycle, or @Right ordered@ when
-- acyclic (audit §9.4). Uses 'Seq.Seq' for @O(1)@ queue pops and 'Set.Set'
-- membership for @O((V + E) log V)@ overall complexity.
kahnTopologicalSortChecked :: [ModuleNode] -> [GraphEdge] -> Either [ModuleName] [ModuleName]
kahnTopologicalSortChecked nodes edges =
  let allNames = Set.toAscList (Set.fromList (map mnName nodes))
      nodeSet = Set.fromList allNames

      depMap :: Map ModuleName (Set ModuleName)
      depMap =
        let initMap = Map.fromList [(n, Set.empty) | n <- allNames]
            insertEdge acc e = case geSource e of
              Just srcMod
                | Set.member srcMod nodeSet
                , Set.member (geTarget e) nodeSet
                , not (geIsSourceImport e)
                , srcMod /= geTarget e ->
                    Map.adjust (Set.insert (geTarget e)) srcMod acc
              _ -> acc
         in foldl' insertEdge initMap edges

      adjMap :: Map ModuleName [ModuleName]
      adjMap =
        let initAdj = Map.fromList [(n, []) | n <- allNames]
            addAdj acc (depMod, deps) =
              foldl' (flip (Map.adjust (depMod :))) acc (Set.toList deps)
         in foldl' addAdj initAdj (Map.toList depMap)

      inDegrees :: Map ModuleName Int
      inDegrees = Map.map Set.size depMap

      initialQueue = Seq.fromList [n | (n, deg) <- Map.toAscList inDegrees, deg == 0]

      drainLoop Seq.Empty _ acc = reverse acc
      drainLoop (n Seq.:<| qs) degs acc =
        let dependents = Map.findWithDefault [] n adjMap
            updateDeg (dMap, newQ) dep =
              let curDeg = Map.findWithDefault 1 dep dMap
                  newDeg = max 0 (curDeg - 1)
                  nextDMap = Map.insert dep newDeg dMap
               in if newDeg == 0
                    then (nextDMap, dep : newQ)
                    else (nextDMap, newQ)
            (nextDegs, newlyFree) = foldl' updateDeg (degs, []) dependents
            nextQueue = qs Seq.>< Seq.fromList (sort newlyFree)
         in drainLoop nextQueue nextDegs (n : acc)

      sortedOrder = drainLoop initialQueue inDegrees []
      placed = Set.fromList sortedOrder
      remaining = filter (`Set.notMember` placed) allNames
   in if null remaining
        then Right sortedOrder
        else Left remaining

-- | Convenience wrapper returning topological order for acyclic graphs, or
-- deterministic sorted leftovers for legacy callers. Prefer
-- 'kahnTopologicalSortChecked' whenever cycles must be distinguished.
kahnTopologicalSort :: [ModuleNode] -> [GraphEdge] -> [ModuleName]
kahnTopologicalSort nodes edges =
  case kahnTopologicalSortChecked nodes edges of
    Right ordered -> ordered
    Left cyc ->
      let cycSet = Set.fromList cyc
          acyclic = [n | n <- Set.toAscList (Set.fromList (map mnName nodes)), n `Set.notMember` cycSet]
       in acyclic <> cyc

-- | Structured result from scanning a source tree, reporting unreadable paths
-- and unresolved edges explicitly instead of swallowing errors (audit F-09).
data GraphScanResult = GraphScanResult
  { gsrNodes :: ![ModuleNode]
  , gsrEdges :: ![GraphEdge]
  , gsrUnreadable :: ![FilePath]
  , gsrUnresolvedEdges :: !Int
  }
  deriving stock (Eq, Show)

-- | Recursively discovers Haskell source files (@.hs@, @.lhs@, @.hs-boot@),
-- returning both discovered files and any unreadable directories.
discoverSourceFilesReport :: FilePath -> IO ([FilePath], [FilePath])
discoverSourceFilesReport dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure ([], [])
    else do
      entriesRes <- trySync (listDirectory dir)
      case entriesRes of
        Left _ -> pure ([], [dir])
        Right entries -> do
          let validEntries = filter (\e -> not (e == ".git" || e == "dist-newstyle" || e == "_build")) entries
          results <-
            mapM
              ( \e -> do
                  let fullPath = dir </> e
                  isDir <- doesDirectoryExist fullPath
                  isFile <- doesFileExist fullPath
                  if isDir
                    then discoverSourceFilesReport fullPath
                    else
                      if isFile && any (`isSuffixOf` e) [".hs", ".lhs", ".hs-boot"]
                        then pure ([fullPath], [])
                        else pure ([], [])
              )
              validEntries
          pure (concatMap fst results, concatMap snd results)

-- | Recursively traverses a directory path to discover Haskell source files.
discoverSourceFiles :: FilePath -> IO [FilePath]
discoverSourceFiles = fmap fst . discoverSourceFilesReport

-- | Scans a source directory upfront and returns nodes, local edges, unreadable
-- paths, and the count of unresolved (non-local/external) imports (audit F-09).
discoverUnitGraphReport :: FilePath -> IO GraphScanResult
discoverUnitGraphReport sourceDir = do
  (files, badDirs) <- discoverSourceFilesReport sourceDir
  readResults <- mapM readNodeAndImports files
  let badFiles = lefts readResults
      validNodesWithImports = rights readResults
      nodes = map fst validNodesWithImports
      knownModuleNames = Set.fromList (map mnName nodes)
      buildEdgeInfo (node, imps) =
        let (localImps, unresolved) =
              foldl'
                ( \(loc, unres) (impName, isSrc) ->
                    let mn = ModuleName impName
                     in if mn == mnName node
                          then (loc, unres)
                          else
                            if Set.member mn knownModuleNames
                              then (GraphEdge (Just (mnName node)) mn isSrc : loc, unres)
                              else (loc, unres + 1)
                )
                ([], 0 :: Int)
                imps
         in (reverse localImps, unresolved)
      edgeInfos = map buildEdgeInfo validNodesWithImports
  pure
    GraphScanResult
      { gsrNodes = nodes
      , gsrEdges = concatMap fst edgeInfos
      , gsrUnreadable = badDirs <> badFiles
      , gsrUnresolvedEdges = sum (map snd edgeInfos)
      }
 where
  readNodeAndImports filePath = do
    contentRes <- trySync (readUtf8File filePath)
    case contentRes of
      Left _ -> pure (Left filePath)
      Right raw -> do
        let content = if ".lhs" `isSuffixOf` filePath then preprocessLhs raw else raw
            mName = fromMaybe "Main" (parseModuleHeader content)
            isBoot = ".hs-boot" `isSuffixOf` filePath
            node =
              ModuleNode
                { mnName = ModuleName mName
                , mnSourcePath = filePath
                , mnIsBoot = isBoot
                }
            imports = parseImports content
        pure (Right (node, imports))

-- | Scans a source directory upfront to discover all modules and their mutual dependency edges.
discoverUnitGraph :: FilePath -> IO ([ModuleNode], [GraphEdge])
discoverUnitGraph sourceDir = do
  res <- discoverUnitGraphReport sourceDir
  pure (gsrNodes res, gsrEdges res)
