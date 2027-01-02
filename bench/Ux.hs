{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | UX benchmark: drives the real analytics and renderer with no terminal and
-- scores what a person would see. Exits non-zero when a budget is missed.
module Main (main) where

import Buildr.Analytics
import Buildr.Event
import Buildr.Model
import Buildr.Theme
import Buildr.View.Render
import Buildr.View.State
import Buildr.Width (visibleWidth)
import Control.Monad (unless)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Fixture
import System.Exit (exitFailure)
import Text.Printf (printf)

report :: BuildModel -> BuildReport
report = buildReport defaultAnalyticsOptions{aoUnitMeta = meta}
 where
  -- The live UI passes plan metadata, which is what names each unit row.
  meta =
    Map.fromList
      [ (unit u, PlanUnit (unit u) (PackageName (unUnitId (unit u))) "0.1.0.0" "test:demo-engine-pass-test" StyleLocal [] Nothing)
      | u <- [1 .. 4]
      ]

-- | A 120x36 state after the build has finished.
finished :: BuildReport -> ViewState
finished r = syncRowOrder r (initialViewState 120 36){vsBuildCompleted = True}

frameLines :: StyledViewFrame -> [StyledLine]
frameLines f =
  svfHeader f
    <> [l | (_, l, _) <- svfTree f]
    <> [l | (l, _, _) <- svfInspectorRows f]
    <> [svfFooter f]

shows' :: Text -> StyledViewFrame -> Bool
shows' needle = any (T.isInfixOf needle . plainStyledLine) . frameLines

-- | Rows whose position changes while modules go through their life cycle.
rowMoves :: Int
rowMoves = go initialModel (initialViewState 120 36) [] (buildEvents 3 8) 0
 where
  go _ _ _ [] n = n
  go m st old (e : es) n =
    let m' = applyEvent m e
        r = report m'
        st' = syncRowOrder r st
        new = map fst (visibleTreeRows r st' `zip` [0 :: Int ..])
        moved = length [() | (i, row) <- zip [0 :: Int ..] old, Just j <- [List.elemIndex row new], i /= j]
     in go m' st' new es (n + moved)

-- | Fewest key presses from the finished screen to the source location view.
keysToSource :: BuildReport -> Maybe Int
keysToSource r = search (0 :: Int) [finished r]
 where
  keys = [VaNextError, VaOpen, VaDown, VaSwitchPane, VaDiagnostics]
  reached st = case vsFocus st of
    FnSource{} -> True
    _ -> False
  search d states
    | any reached states = Just d
    | d >= 5 = Nothing
    | otherwise = search (d + 1) [applyViewAction r k st | st <- states, k <- keys]

main :: IO ()
main = do
  let bad = report (modelOf failedEvents)
      first = renderUnifiedStyledFrame bad (finished bad)
      errView = renderUnifiedStyledFrame bad (applyViewAction bad VaNextError (finished bad))
      big = report (modelOf (buildEvents 4 30))
      narrow = renderUnifiedStyledFrame big (finished big)
      leftPane = (120 * 48) `div` 100
      clipped = length [() | (_, l, _) <- svfTree narrow, visibleWidth (plainStyledLine l) > leftPane]
      multiline = length [() | l <- frameLines errView, (_, t) <- l, "\n" `T.isInfixOf` t]
      pending = bcPending (brCounts bad)
      contrastFails = length [() | (_, _, ok) <- checkThemeContrast rasikaTheme, not ok]
      checks :: [(Text, Int, Int)] -- name, measured, budget (maximum allowed)
      checks =
        [ ("rows that move during a build", rowMoves, 0)
        , ("error text missing from first screen", fromEnum (not (shows' "Couldn't match" first)), 0)
        , ("keys from finished screen to source", maybe 99 id (keysToSource bad), 2)
        , ("text pieces containing a newline", multiline, 0)
        , ("tree rows clipped at 120 columns", clipped, 0)
        , ("modules still 'waiting' after failure", pending, 0)
        , ("text colours below contrast budget", contrastFails, 0)
        ]
  results <- mapM (\(n, got, lim) -> do
      printf "%-42s %5d  (budget %d)  %s\n" (T.unpack n) got lim (if got <= lim then "ok" else "FAIL" :: String)
      pure (got <= lim)) checks
  unless (and results) exitFailure
