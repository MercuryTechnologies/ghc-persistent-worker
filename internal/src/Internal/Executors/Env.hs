module Internal.Executors.Env where

import Control.Concurrent (withMVar)
import Control.Concurrent.MVar (MVar)
import Control.Lens (Lens', at, (^.))
import Data.Generics.Labels ()
import Types.Api (Event, ExecutorId (..))
import Types.Executor.Transport (ExecutorTransport)
import Internal.Executors.Registry (ManagedExecutor (..), ExecutorRegistry)
import Types.Log (Logger)
import Types.State (WorkerState (..))

-- | Resources for executor lifecycle management.
data ExecutorsEnv =
  ExecutorsEnv {
    worker :: MVar WorkerState,
    executors :: MVar ExecutorRegistry,
    publishEvent :: Event -> IO (),
    transport :: ExecutorTransport,
    logger :: Logger
  }

executorLens :: ExecutorId -> Lens' ExecutorRegistry (Maybe ManagedExecutor)
executorLens executorId =
  #executors . at executorId

lookupExecutor :: ExecutorId -> ExecutorRegistry -> Maybe ManagedExecutor
lookupExecutor executorId state =
  state ^. executorLens executorId

lookupExecutorMVar :: ExecutorId -> MVar ExecutorRegistry -> IO (Maybe ManagedExecutor)
lookupExecutorMVar executorId stateVar =
  withMVar stateVar (pure . lookupExecutor executorId)
