{-# LANGUAGE OverloadedStrings #-}

-- | Synthetic builds shared by the speed and UX benchmarks.
module Fixture
  ( unit
  , modName
  , ev
  , buildEvents
  , modelOf
  , failedEvents
  ) where

import Buildr.Event
import Buildr.Model
import Data.Int (Int64)
import Data.List qualified as List
import Data.Text qualified as T

unit :: Int -> UnitId
unit u = UnitId ("pkg-" <> T.pack (show u) <> "-0.1-inplace")

modName :: Int -> ModuleName
modName i = ModuleName ("Mod.M" <> T.pack (show i))

ev :: Int -> EventPayload -> Event
ev i = mkEvent (fromIntegral i) (fromIntegral i * 1000000) SrcGhc ValueReported

plan :: Int -> EventPayload
plan units =
  PayloadPlanReady
    [PlanUnit (unit u) (PackageName ("demo-engine-" <> T.pack (show u))) "0.1.0.0" "test:demo-engine-pass-test" StyleLocal [] Nothing | u <- [1 .. units]]

-- | One chain-shaped graph per unit, so the critical path has real work to do.
graph :: Int -> Int -> EventPayload
graph u n =
  PayloadGraphKnown
    (unit u)
    [ModuleNode (modName i) "src/M.hs" False | i <- [1 .. n]]
    [GraphEdge (Just (modName i)) (modName (i - 1)) False | i <- [2 .. n]]

lifecycle :: Int -> Int -> Int -> [EventPayload]
lifecycle u n i =
  PayloadModuleStarted (unit u) (modName i) i n "src/M.hs" "M.o" Nothing
    : [PayloadModulePhase (unit u) (modName i) p (fromIntegral i) 4096 Nothing | p <- ["Parser", "Renamer/typechecker", "CodeGen"]]
      <> [PayloadModuleFinished (unit u) (modName i)]

-- | A successful build of @units * perUnit@ modules.
buildEvents :: Int -> Int -> [Event]
buildEvents units perUnit =
  zipWith ev [1 ..] $
    plan units
      : [graph u perUnit | u <- [1 .. units]]
        <> concat [lifecycle u perUnit i | u <- [1 .. units], i <- [1 .. perUnit]]

modelOf :: [Event] -> BuildModel
modelOf = List.foldl' applyEvent initialModel

-- | Module 2 of 6 fails with a multi-line GHC message.
failedEvents :: [Event]
failedEvents =
  zipWith ev [1 ..] $
    [plan 2, graph 1 6, graph 2 6]
      <> lifecycle 1 6 1
      <> [ PayloadModuleStarted (unit 1) (modName 2) 2 6 "src/M.hs" "M.o" Nothing
         , PayloadDiagnostic
             (Just (unit 1))
             ( DiagnosticPayload
                 SeverityError
                 (Just 83865)
                 (SourceSpan "src/M.hs" 17 25 17 26)
                 [ "Couldn't match expected type `Text' with actual type `Int'"
                 , "In the expression: c\nIn an equation for `formatCents': formatCents (Cents c) = c"
                 ]
                 []
                 Nothing
             )
         , PayloadUnitFailed (unit 1) 1 Nothing
         , PayloadBuildDone BuildFailed (BuildCounts 1 0 1 0 4) (2000000000 :: Int64)
         ]
