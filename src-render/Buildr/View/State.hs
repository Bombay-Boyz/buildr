-- |
-- Module      : Buildr.View.State
-- Description : Pure focus, stable row ordering, and Level 0-4 drill-down state for the unified view.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Holds stable node identity (never a raw row index), preserves row positions
-- across live updates, and implements total keyboard state transitions across
-- the Build -> Unit -> Module -> Phase/Diagnostic -> Source drill-down hierarchy.
module Buildr.View.State
  ( ActivePane (..)
  , FocusNode (..)
  , DrillLevel (..)
  , TreeRow (..)
  , ViewAction (..)
  , ViewState (..)
  , initialViewState
  , focusDrillLevel
  , inspectorItems
  , isLeafFocus
  , syncRowOrder
  , visibleTreeRows
  , applyViewAction
  ) where

import Buildr.Analytics
  ( BuildReport (..)
  , CriticalPathReport (..)
  , CriticalPathStep (..)
  , DiagnosticGroup (..)
  , ModuleKey
  , ModuleReport (..)
  , PhaseReport (..)
  , UnitReport (..)
  , isModuleStateFailed
  )
import Buildr.Event (DiagnosticPayload (diagSeverity, diagSpan), DiagnosticSeverity (SeverityWarning), ModuleName (..), PackageName (..), SourceSpan (..), UnitId (..))
import Buildr.Model (UnitStatus (UnitPlanned))
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Which pane currently owns Up/Down/Enter navigation.
data ActivePane
  = PaneTree
  | PaneInspector
  deriving stock (Eq, Ord, Show)

-- | Stable node identity used for focus and drill-down across updates.
data FocusNode
  = FnBuild
  | FnGraph
  | FnCriticalPath
  | FnDiagnostics
  | FnHistory
  | FnUnit !UnitId
  | FnModule !UnitId !ModuleName
  | FnPhase !UnitId !ModuleName !Text
  | FnDiagnostic !Int
  | FnSource !UnitId !ModuleName !Int
  deriving stock (Eq, Ord, Show)

-- | Drill-down depth matching the unified view specification (Levels 0-4).
data DrillLevel
  = LevelBuild
  | LevelUnit
  | LevelModule
  | LevelDetail
  | LevelSource
  deriving stock (Eq, Show)

-- | Maps a focus node to its drill-down depth.
focusDrillLevel :: FocusNode -> DrillLevel
focusDrillLevel = \case
  FnBuild -> LevelBuild
  FnGraph -> LevelBuild
  FnCriticalPath -> LevelBuild
  FnDiagnostics -> LevelBuild
  FnHistory -> LevelBuild
  FnUnit _ -> LevelUnit
  FnModule _ _ -> LevelModule
  FnPhase{} -> LevelDetail
  FnDiagnostic _ -> LevelDetail
  FnSource{} -> LevelSource

-- | One stable row in the left tree pane.
data TreeRow
  = TrUnit !UnitId
  | TrModule !UnitId !ModuleName
  deriving stock (Eq, Show)

-- | Pure keyboard / UI events accepted by the unified view.
data ViewAction
  = VaUp
  | VaDown
  | VaOpen
  | VaBack
  | VaNextError
  | VaGraph
  | VaCriticalPath
  | VaDiagnostics
  | VaHistory
  | VaSearchStart
  | VaSearchChar !Char
  | VaSearchBackspace
  | VaSearchAccept
  | VaSearchCancel
  | VaToggleWarnings
  | VaToggleFailedOnly
  | VaToggleExpand
  | VaSwitchPane
  | VaOpenEditor
  | VaResize !Int !Int
  | VaQuit
  deriving stock (Eq, Show)

-- | Pure state for the unified interactive view.
data ViewState = ViewState
  { vsFocus :: !FocusNode
  , vsActivePane :: !ActivePane
  , vsInspectorIdx :: !Int
  , vsBreadcrumb :: ![FocusNode]
  , vsExpandedUnits :: !(Set UnitId)
  , vsUnitOrder :: ![UnitId]
  , vsModuleOrder :: !(Map UnitId [ModuleName])
  , vsShowWarnings :: !Bool
  , vsFailedOnly :: !Bool
  , vsSearchActive :: !Bool
  , vsSearchQuery :: !Text
  , vsInspectorOpen :: !Bool
  , vsCols :: !Int
  , vsRows :: !Int
  , vsBuildCompleted :: !Bool
  , vsShouldQuit :: !Bool
  , vsStatusNotice :: !(Maybe Text)
  , vsOpenEditor :: !(Maybe (FilePath, Int))
  }
  deriving stock (Eq, Show)

-- | Creates initial view state for a given terminal size.
initialViewState :: Int -> Int -> ViewState
initialViewState cols rows =
  ViewState
    { vsFocus = FnBuild
    , vsActivePane = PaneTree
    , vsInspectorIdx = 0
    , vsBreadcrumb = []
    , vsExpandedUnits = Set.empty
    , vsUnitOrder = []
    , vsModuleOrder = Map.empty
    , vsShowWarnings = True
    , vsFailedOnly = False
    , vsSearchActive = False
    , vsSearchQuery = ""
    , vsInspectorOpen = cols >= 100
    , vsCols = max 20 cols
    , vsRows = max 6 rows
    , vsBuildCompleted = False
    , vsShouldQuit = False
    , vsStatusNotice = Nothing
    , vsOpenEditor = Nothing
    }

-- | Appends newly discovered units and modules without ever re-sorting or
-- removing rows that have already been displayed (eliminating row churn).
syncRowOrder :: BuildReport -> ViewState -> ViewState
syncRowOrder rep st =
  let seenUnits = Set.fromList (vsUnitOrder st)
      newUnitIds = [urId u | u <- brUnits rep, Set.notMember (urId u) seenUnits]
      unitOrder' = vsUnitOrder st <> newUnitIds
      stepModOrder acc u =
        let uid = urId u
            existing = Map.findWithDefault [] uid acc
            seenMods = Set.fromList existing
            fresh = [mrName m | m <- urModules u, Set.notMember (mrName m) seenMods]
         in Map.insert uid (existing <> fresh) acc
      modOrder' = foldl' stepModOrder (vsModuleOrder st) (brUnits rep)
      -- Auto-expand units on first discovery so users see modules immediately
      expanded' = foldl' (flip Set.insert) (vsExpandedUnits st) newUnitIds
      st' =
        st
          { vsUnitOrder = unitOrder'
          , vsModuleOrder = modOrder'
          , vsExpandedUnits = expanded'
          }
      -- Prefer focusing a unit with modules (or failed) over empty boot libraries.
      focus' = case vsFocus st of
        FnBuild -> case visibleTreeRows rep st' of
          (r : _) -> rowToFocus r
          [] -> FnBuild
        FnUnit curU
          | Just u <- find (\ur -> urId ur == curU) (brUnits rep)
          , null (urModules u)
          , not (all (null . urModules) (brUnits rep)) ->
              case visibleTreeRows rep st' of
                (r : _) -> rowToFocus r
                [] -> FnUnit curU
        other -> other
   in st'{vsFocus = focus'}

-- | Produces the flat, stably ordered tree rows matching current expansion and filters.
-- Hides empty planned dependency/boot units once at least one unit has modules.
visibleTreeRows :: BuildReport -> ViewState -> [TreeRow]
visibleTreeRows rep st =
  let unitMap = Map.fromList [(urId u, u) | u <- brUnits rep]
      hasRealUnits = not (all (null . urModules) (brUnits rep))
      q = T.toLower (T.strip (vsSearchQuery st))
      matchesQuery txt = T.null q || q `T.isInfixOf` T.toLower txt
      modVisible mr =
        (not (vsFailedOnly st) || isModuleStateFailed (mrState mr))
          && matchesQuery (showModuleName (mrName mr))
      forUnit uid = case Map.lookup uid unitMap of
        Nothing -> []
        Just u
          | hasRealUnits && null (urModules u) && urStatus u == UnitPlanned && T.null q -> []
          | otherwise ->
              let modMap = Map.fromList [(mrName m, m) | m <- urModules u]
                  orderedNames = Map.findWithDefault [] uid (vsModuleOrder st)
                  mods = [m | mn <- orderedNames, Just m <- [Map.lookup mn modMap], modVisible m]
                  unitMatches =
                    not (vsFailedOnly st)
                      && (T.null q || matchesQuery (showUnitLabel u) || not (null mods))
                  modRows =
                    if Set.member uid (vsExpandedUnits st) || not (T.null q) || vsFailedOnly st
                      then [TrModule uid (mrName m) | m <- mods]
                      else []
               in [TrUnit uid | unitMatches || not (null modRows)] <> modRows
   in concatMap forUnit (vsUnitOrder st)

showModuleName :: ModuleName -> Text
showModuleName = unModuleName

showUnitLabel :: UnitReport -> Text
showUnitLabel u = unPackageName (urPackage u) <> " " <> unUnitId (urId u) <> " " <> fromMaybe "" (urComponent u)

rowToFocus :: TreeRow -> FocusNode
rowToFocus = \case
  TrUnit uid -> FnUnit uid
  TrModule uid mn -> FnModule uid mn

-- | Total state transition for every keyboard/UI action in the unified view.
applyViewAction :: BuildReport -> ViewAction -> ViewState -> ViewState
applyViewAction rep action st
  | vsSearchActive st = case action of
      VaSearchChar c -> st{vsSearchQuery = vsSearchQuery st <> T.singleton c}
      VaSearchBackspace ->
        let q = vsSearchQuery st
         in st{vsSearchQuery = if T.null q then "" else T.take (T.length q - 1) q}
      VaSearchAccept ->
        let st' = st{vsSearchActive = False, vsStatusNotice = Nothing}
         in focusFirstVisible rep st'
      VaSearchCancel -> st{vsSearchActive = False, vsSearchQuery = "", vsStatusNotice = Nothing}
      VaQuit -> st{vsSearchActive = False}
      _ -> st
  | otherwise = case action of
      VaQuit -> st{vsShouldQuit = True}
      VaResize cols rows ->
        st
          { vsCols = max 20 cols
          , vsRows = max 6 rows
          , vsInspectorOpen = cols >= 100 || vsInspectorOpen st
          }
      VaToggleWarnings ->
        let nw = not (vsShowWarnings st)
         in st{vsShowWarnings = nw, vsStatusNotice = Just (if nw then "warnings shown" else "warnings hidden")}
      VaToggleFailedOnly ->
        let nf = not (vsFailedOnly st)
            st' = st{vsFailedOnly = nf, vsStatusNotice = Just (if nf then "filter: failed modules only" else "filter: all modules")}
         in if nf then focusFirstModuleOrRow rep st' else st'
      VaToggleExpand -> toggleExpandUnit st
      VaSwitchPane -> switchPane rep st
      VaOpenEditor -> requestEditorLaunch rep st
      VaSearchStart -> st{vsSearchActive = True, vsStatusNotice = Just "search modules/packages (Enter to keep, Esc to clear)"}
      VaSearchChar _ -> st
      VaSearchBackspace -> st
      VaSearchAccept -> st
      VaSearchCancel -> st{vsSearchQuery = "", vsStatusNotice = Nothing}
      VaGraph -> pushFocus FnGraph st{vsActivePane = PaneInspector, vsInspectorIdx = 0, vsInspectorOpen = True, vsStatusNotice = Nothing}
      VaCriticalPath ->
        case brCriticalPath rep of
          CprEmpty -> st{vsStatusNotice = Just "no critical path measurements yet"}
          _ -> pushFocus FnCriticalPath st{vsActivePane = PaneInspector, vsInspectorIdx = 0, vsInspectorOpen = True, vsStatusNotice = Nothing}
      VaDiagnostics -> pushFocus FnDiagnostics st{vsActivePane = PaneInspector, vsInspectorIdx = 0, vsInspectorOpen = True, vsStatusNotice = Nothing}
      VaHistory -> pushFocus FnHistory st{vsActivePane = PaneInspector, vsInspectorIdx = 0, vsInspectorOpen = True, vsStatusNotice = Nothing}
      VaNextError -> nextErrorFocus rep st
      VaUp -> moveFocus rep (-1) st
      VaDown -> moveFocus rep 1 st
      VaOpen -> openFocus rep st
      VaBack -> backFocus st

-- | Drillable child nodes displayed inside the right inspector pane for the current focus.
inspectorItems :: BuildReport -> ViewState -> [FocusNode]
inspectorItems rep st = case vsFocus st of
  FnBuild ->
    [FnGraph, FnDiagnostics, FnHistory]
      <> [FnCriticalPath | case brCriticalPath rep of CprEmpty -> False; _ -> True]
  FnGraph ->
    let localUnits = [u | u <- brUnits rep, not (null (urModules u))]
        shownUnits = if null localUnits then brUnits rep else localUnits
     in [FnUnit (urId u) | u <- shownUnits]
  FnCriticalPath -> case brCriticalPath rep of
    CprChain steps _ _ _ -> [FnModule (cpsUnit s) (cpsModule s) | s <- steps]
    CprSingle s _ -> [FnModule (cpsUnit s) (cpsModule s)]
    _ -> []
  FnDiagnostics ->
    let ds =
          if vsShowWarnings st
            then brDiagnostics rep
            else filter (\g -> diagSeverity (dgPayload g) /= SeverityWarning) (brDiagnostics rep)
     in [FnDiagnostic (dgId g) | g <- ds]
  FnHistory -> []
  FnUnit uid -> case find (\u -> urId u == uid) (brUnits rep) of
    Nothing -> []
    Just u -> [FnModule uid (mrName m) | m <- urModules u]
  FnModule uid mn -> case findModule rep uid mn of
    Nothing -> []
    Just mr ->
      [FnDiagnostic (dgId d) | d <- mrDiagnostics mr]
        <> [FnPhase uid mn (prName p) | p <- mrPhases mr]
  FnPhase{} -> []
  FnDiagnostic dId -> case find (\g -> dgId g == dId) (brDiagnostics rep) of
    Just g | Just uid <- dgUnit g ->
      case firstModuleForDiag rep g of
        Just mn -> [FnSource uid mn dId]
        Nothing -> []
    _ -> []
  FnSource{} -> []

-- | True when the current focus node cannot be drilled down any further.
isLeafFocus :: BuildReport -> ViewState -> Bool
isLeafFocus rep st = null (inspectorItems rep st)

toggleExpandUnit :: ViewState -> ViewState
toggleExpandUnit st = case vsFocus st of
  FnUnit uid ->
    let expSet = vsExpandedUnits st
        exp' = if Set.member uid expSet then Set.delete uid expSet else Set.insert uid expSet
     in st{vsExpandedUnits = exp', vsStatusNotice = Nothing}
  _ -> st

switchPane :: BuildReport -> ViewState -> ViewState
switchPane rep st = case vsActivePane st of
  PaneTree ->
    let items = inspectorItems rep st
        idx' = if null items then 0 else max 0 (min (length items - 1) (vsInspectorIdx st))
     in st{vsActivePane = PaneInspector, vsInspectorIdx = idx', vsInspectorOpen = True, vsStatusNotice = Nothing}
  PaneInspector ->
    st{vsActivePane = PaneTree, vsStatusNotice = Nothing}

requestEditorLaunch :: BuildReport -> ViewState -> ViewState
requestEditorLaunch rep st =
  let diagTarget dId = do
        g <- find (\d -> dgId d == dId) (brDiagnostics rep)
        let sp = diagSpan (dgPayload g)
        if null (spanFile sp)
          then Nothing
          else Just (spanFile sp, max 1 (spanStartLine sp))
      modTarget uid mn = do
        mr <- findModule rep uid mn
        if null (mrSourcePath mr)
          then Nothing
          else Just (mrSourcePath mr, 1)
      mTarget = case vsFocus st of
        FnSource _ _ dId -> diagTarget dId
        FnDiagnostic dId -> diagTarget dId
        FnModule uid mn -> modTarget uid mn
        _ -> Nothing
   in case mTarget of
        Just target -> st{vsOpenEditor = Just target, vsStatusNotice = Nothing}
        Nothing -> st{vsStatusNotice = Just "no source file available for editor"}

focusFirstVisible :: BuildReport -> ViewState -> ViewState
focusFirstVisible rep st =
  let rows = visibleTreeRows rep st
      focuses = map rowToFocus rows
   in if vsFocus st `elem` focuses
        then st
        else case focuses of
          (f0 : _) -> st{vsFocus = f0}
          [] -> st

focusFirstModuleOrRow :: BuildReport -> ViewState -> ViewState
focusFirstModuleOrRow rep st =
  let rows = visibleTreeRows rep st
      modFocuses = [FnModule u m | TrModule u m <- rows]
   in case modFocuses of
        (f0 : _) -> st{vsFocus = f0, vsInspectorOpen = True}
        [] -> focusFirstVisible rep st

pushFocus :: FocusNode -> ViewState -> ViewState
pushFocus target st
  | vsFocus st == target = st
  | otherwise = st{vsFocus = target, vsInspectorIdx = 0, vsBreadcrumb = vsFocus st : vsBreadcrumb st}

backFocus :: ViewState -> ViewState
backFocus st = case vsBreadcrumb st of
  (prev : rest) ->
    st
      { vsFocus = prev
      , vsBreadcrumb = rest
      , vsInspectorIdx = 0
      , vsInspectorOpen = vsCols st >= 100 || focusDrillLevel prev /= LevelBuild
      , vsStatusNotice = Nothing
      }
  [] ->
    if vsActivePane st == PaneInspector
      then st{vsActivePane = PaneTree, vsStatusNotice = Nothing}
      else
        if vsCols st < 100 && vsInspectorOpen st
          then st{vsInspectorOpen = False, vsStatusNotice = Nothing}
          else st{vsStatusNotice = Nothing}

moveFocus :: BuildReport -> Int -> ViewState -> ViewState
moveFocus rep delta st
  | vsActivePane st == PaneInspector =
      let items = inspectorItems rep st
       in if null items
            then st{vsInspectorIdx = 0}
            else
              let j = max 0 (min (length items - 1) (vsInspectorIdx st + delta))
               in st{vsInspectorIdx = j, vsStatusNotice = Nothing}
  | otherwise = moveInTree
 where
  moveInTree =
    let rows = visibleTreeRows rep st
        focuses = map rowToFocus rows
     in case focuses of
          [] -> st
          (f0 : _) -> case elemIdx (vsFocus st) focuses of
            Nothing -> st{vsFocus = f0}
            Just i ->
              let j = max 0 (min (length focuses - 1) (i + delta))
               in case drop j focuses of
                    (f : _) -> st{vsFocus = f, vsInspectorIdx = 0, vsStatusNotice = Nothing}
                    [] -> st

openFocus :: BuildReport -> ViewState -> ViewState
openFocus rep st
  | vsActivePane st == PaneInspector =
      let items = inspectorItems rep st
       in case drop (max 0 (vsInspectorIdx st)) items of
            (target : _) ->
              pushFocus target st{vsActivePane = PaneInspector, vsInspectorIdx = 0, vsInspectorOpen = True, vsStatusNotice = Nothing}
            [] ->
              st{vsStatusNotice = Just "leaf level — no further drill-down (Esc/← back)"}
  | otherwise = case vsFocus st of
      FnUnit uid ->
        st
          { vsExpandedUnits = Set.insert uid (vsExpandedUnits st)
          , vsActivePane = PaneInspector
          , vsInspectorIdx = 0
          , vsInspectorOpen = True
          , vsStatusNotice = Nothing
          }
      FnModule _ _ ->
        st
          { vsActivePane = PaneInspector
          , vsInspectorIdx = 0
          , vsInspectorOpen = True
          , vsStatusNotice = Nothing
          }
      FnBuild ->
        case visibleTreeRows rep st of
          (r : _) -> pushFocus (rowToFocus r) st{vsInspectorOpen = True}
          [] -> st
      _ -> st{vsActivePane = PaneInspector, vsInspectorOpen = True}

nextErrorFocus :: BuildReport -> ViewState -> ViewState
nextErrorFocus rep st =
  let failedMods :: [ModuleKey]
      failedMods = [(mrUnit m, mrName m) | u <- brUnits rep, m <- urModules u, isModuleStateFailed (mrState m)]
      diagIds = [dgId d | d <- brDiagnostics rep]
      targets = [FnModule u m | (u, m) <- failedMods] <> [FnDiagnostic d | d <- diagIds]
   in case targets of
        [] -> st{vsStatusNotice = Just "no errors or diagnostics"}
        (t0 : _) ->
          let nextTarget = case elemIdx (vsFocus st) targets of
                Just i -> case drop ((i + 1) `mod` length targets) targets of
                  (t : _) -> t
                  [] -> t0
                Nothing -> t0
           in pushFocus nextTarget st{vsActivePane = PaneInspector, vsInspectorIdx = 0, vsInspectorOpen = True, vsStatusNotice = Nothing}

findModule :: BuildReport -> UnitId -> ModuleName -> Maybe ModuleReport
findModule rep uid mn = do
  u <- find (\ur -> urId ur == uid) (brUnits rep)
  find (\mr -> mrName mr == mn) (urModules u)

firstModuleForDiag :: BuildReport -> DiagnosticGroup -> Maybe ModuleName
firstModuleForDiag rep g = do
  uid <- dgUnit g
  u <- find (\ur -> urId ur == uid) (brUnits rep)
  mrName <$> find (any (\dg -> dgId dg == dgId g) . mrDiagnostics) (urModules u)

elemIdx :: (Eq a) => a -> [a] -> Maybe Int
elemIdx target = go 0
 where
  go _ [] = Nothing
  go i (x : xs)
    | x == target = Just i
    | otherwise = go (i + 1) xs
