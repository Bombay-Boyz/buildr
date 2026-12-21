-- |
-- Module      : Buildr.Estimate
-- Description : Remaining-time estimate from timing history, labelled as such.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
--
-- Report §6.3 A ("honest progress"): an estimate of the compile work left,
-- built only from this project's own timing history, always shown with how
-- much of it the history covers. With no history the answer is "unknown";
-- nothing is extrapolated from module counts or elapsed time.
module Buildr.Estimate
  ( Estimate (..)
  , estimateRemaining
  , renderEstimate
  ) where

import Buildr.Event (ModuleName, UnitId)
import Buildr.Model
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T

data Estimate
  = NothingLeft
  | NoHistory !Int                  -- ^ modules left, none with history
  | Estimate !Int64 !Int !Int !Int
    -- ^ work ms (median of covered modules, minus elapsed), remaining modules
    --   with history, remaining modules, concurrency slots
  deriving stock (Eq, Show)

-- | @usual unit module@ is the median duration from history, if any.
estimateRemaining :: (UnitId -> ModuleName -> Maybe Int64) -> BuildModel -> Estimate
estimateRemaining usual m =
  let remaining = [ (uiId u, mi) | u <- Map.elems (bmUnits m), mi <- Map.elems (uiModules u), isLeft (miStatus mi) ]
      known = [ (left, mi) | (uid, mi) <- remaining, Just ms <- [usual uid (miName mi)], let left = minus mi ms ]
      minus mi ms = case miStatus mi of
        ModCompiling started -> max 0 (ms - max 0 ((bmClockNs m - started) `div` 1000000))
        _                    -> ms
  in case (remaining, known) of
       ([], _) -> NothingLeft
       (_, []) -> NoHistory (length remaining)
       _       -> Estimate (sum (map fst known)) (length known) (length remaining) (max 1 (bmTotalSlots m))
  where
    isLeft st = case st of
      ModPending     -> True
      ModCompiling _ -> True
      _              -> False

renderEstimate :: Estimate -> Maybe Text
renderEstimate e = case e of
  NothingLeft -> Nothing
  NoHistory n -> Just ("Time left: unknown (no timing history yet for the " <> T.pack (show n) <> " remaining modules)")
  Estimate ms cov left slots ->
    Just ( "Time left: ≈ " <> secs ms <> " of compile work (estimate from history of "
        <> T.pack (show cov) <> "/" <> T.pack (show left) <> " remaining modules"
        <> (if slots > 1 then "; serial total, " <> T.pack (show slots) <> " slots" else "") <> ")")
  where
    secs x = let s = fromIntegral x / 1000 :: Double
             in T.pack (show (fromIntegral (round (s * 10) :: Int) / 10 :: Double)) <> "s"
