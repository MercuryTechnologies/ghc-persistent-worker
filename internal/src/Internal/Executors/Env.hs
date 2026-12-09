module Internal.Executors.Env where

import Control.Concurrent (withMVar)
import Control.Concurrent.MVar (MVar)
import Control.Lens (Lens', at, (^.))
import Data.Generics.Labels ()
import Types.Api (Event, ExecutorId (..))
import Types.Executor.Transport (ExecutorTransport)
import Internal.Executors.State (ExecutorState (..), ExecutorsState)
import Types.Log (Logger)
import Types.State (WorkerState (..))

-- | Resources for executor lifecycle management.
data ExecutorsEnv =
  ExecutorsEnv {
    worker :: MVar WorkerState,
    executors :: MVar ExecutorsState,
    publishEvent :: Event -> IO (),
    transport :: ExecutorTransport,
    logger :: Logger
  }

executorLens :: ExecutorId -> Lens' ExecutorsState (Maybe ExecutorState)
executorLens executorId =
  #executors . at executorId

lookupExecutor :: ExecutorId -> ExecutorsState -> Maybe ExecutorState
lookupExecutor executorId state =
  state ^. executorLens executorId

lookupExecutorMVar :: ExecutorId -> MVar ExecutorsState -> IO (Maybe ExecutorState)
lookupExecutorMVar executorId stateVar =
  withMVar stateVar (pure . lookupExecutor executorId)
