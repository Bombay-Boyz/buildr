-- |
-- Module      : Buildr.Signal
-- Description : Process group signal forwarding, terminal restoration, and graceful cancellation.
-- Copyright   : (c) bombay boyz, 2026
-- License     : MIT
-- Maintainer  : 259497327+Bombay-Boyz@users.noreply.github.com
-- Stability   : experimental
module Buildr.Signal
  ( -- * Signal Forwarding & Process Tree Termination
    forwardSignalToProcessGroup
  , forwardAbortSignals
  , terminateProcessTree
  , isWindowsProcessModel
  , withKillOnCloseJob
  , withProcessGroupSignals
  , withWindowResizeHandler
    -- * Terminal State Restoration
  , setupTerminal
  , restoreTerminal
  , withTerminalRestored
    -- * Cancellation Outcomes
  , markModelCancelled
  , formatCancellationSummary
  ) where

import Buildr.Event (BuildOutcome (..))
import Buildr.Exception (ignoreIO)
import Buildr.Model
  ( BuildLifecycle (..)
  , BuildModel (..)
  , ModuleInfo (..)
  , ModuleStatus (..)
  , UnitInfo (..)
  , UnitStatus (..)
  )
import Buildr.Platform.Signal
  ( forwardAbortSignals
  , forwardSignalToProcessGroup
  , isWindowsProcessModel
  , terminateProcessTree
  , withKillOnCloseJob
  , withProcessGroupSignals
  , withWindowResizeHandler
  )
import Buildr.View (renderSummaryBlock)
import Control.Exception (bracket_)
import Control.Monad (when)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import System.IO
  ( BufferMode (..)
  , hFlush
  , hIsTerminalDevice
  , hSetBuffering
  , hSetEcho
  , stdin
  , stdout
  )

-- | Configures terminal settings: hides cursor and disables echo/buffering when attached to a TTY.
setupTerminal :: Bool -> IO ()
setupTerminal isTty = do
  outTty <- hIsTerminalDevice stdout
  when outTty (putStr "\ESC[?25l" >> hFlush stdout)
  when isTty $ do
    ignoreIO (hSetBuffering stdin NoBuffering)
    ignoreIO (hSetEcho stdin False)

-- | Guarantees terminal restoration: reveals cursor, restores line buffering, and enables echo.
restoreTerminal :: Bool -> IO ()
restoreTerminal isTty = do
  outTty <- hIsTerminalDevice stdout
  when outTty (putStr "\ESC[?25h" >> hFlush stdout)
  when isTty $ do
    ignoreIO (hSetEcho stdin True)
    ignoreIO (hSetBuffering stdin LineBuffering)

-- | Exception-safe wrapper guaranteeing terminal restoration under all exit paths.
withTerminalRestored :: Bool -> IO a -> IO a
withTerminalRestored isTty =
  bracket_ (setupTerminal isTty) (restoreTerminal isTty)

-- | Updates the pure model to record cancellation per §20 (audit F-06).
markModelCancelled :: BuildModel -> BuildModel
markModelCancelled model = model
  { bmLifecycle = BuildFinished BuildCancelled
  , bmBusySlots = 0
  , bmUnits     = Map.map settleUnit (bmUnits model)
  }
  where
    settleMod m = case miStatus m of
      ModPending     -> m { miStatus = ModNotReached }
      ModCompiling _ -> m { miStatus = ModNotReached }
      _              -> m
    isUnfinished m = case miStatus m of
      ModPending     -> True
      ModCompiling _ -> True
      _              -> False
    settleUnit u =
      let hasUnfinished = any isUnfinished (Map.elems (uiModules u))
      in case uiStatus u of
           UnitPlanned | hasUnfinished ->
             u { uiStatus = UnitStopped, uiModules = Map.map settleMod (uiModules u) }
           UnitBuilding _ ->
             u { uiStatus = UnitStopped, uiModules = Map.map settleMod (uiModules u) }
           _ -> u

-- | Formats an honest partial summary block documenting completed modules and elapsed time.
formatCancellationSummary :: BuildModel -> Int64 -> Text
formatCancellationSummary model wallNs =
  renderSummaryBlock (markModelCancelled model) wallNs
