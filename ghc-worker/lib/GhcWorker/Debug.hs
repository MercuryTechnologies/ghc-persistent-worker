{-# LANGUAGE CPP #-}

module GhcWorker.Debug where

import Control.Concurrent (MVar)
import Types.Log (Logger)
import Types.Settings (Settings)
import Types.State (WorkerState)
import Types.Target (TargetSpec)

#ifdef GHC_DEBUG

import GHC.Debug.Stub (withGhcDebugUnix)
import Internal.Debug (debugSocketPath)
import Types.FeatureFlags (Feature (..))
import Types.Settings (featureOn)

#endif

#if __DEBUG__

import Data.Text qualified as Text
import Internal.State (dumpState)

#endif

withGhcDebug :: Settings -> TargetSpec -> IO a -> IO a

#ifdef GHC_DEBUG

withGhcDebug settings target action =
  if featureOn FeatureInstrument settings
  then withGhcDebugUnix (debugSocketPath target) action
  else action
#else

withGhcDebug _ _ action = action

#endif

dumpState ::
  Logger ->
  MVar WorkerState ->
  Maybe String ->
  IO ()

#if __DEBUG__

dumpState logger state exception =
  withMVar state \ WorkerState {make = MakeState {moduleGraphState, hug}} -> do
    write "-----------------"
    write "Request failed!"
    traverse_ write exception
    write "-----------------"
    write "Module graph:"
    writeD (showModGraph moduleGraphState.moduleGraph)
    write "-----------------"
    write "Home unit graph:"
    writeD =<< showHugShort hug
  where
    write = logger.debug . Text.pack
    writeD = logger.debugD

#else

dumpState _ _ _ = pure ()

#endif
