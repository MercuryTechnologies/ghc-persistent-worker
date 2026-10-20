module Types.Executors.State where

import Control.Concurrent.Async (Async)
import Data.Map (Map)
import GHC.Generics (Generic)
import System.OsPath (OsPath)
import Types.Api (ExecutorId, MemoryUsage)
import Types.Executors.Process (ExecutorProcess)

-- | Resources and state for an executor.
data ExecutorState =
  ExecutorState {
    executor :: ExecutorProcess,
    thread :: Async (),
    -- | Last reported memory usage.
    --
    -- TODO should this not be the maxiumum?
    memory :: MemoryUsage
  }
  deriving stock (Generic)

-- | State for executor management in the main worker process.
data ExecutorsState =
  ExecutorsState {
    tempDir :: OsPath,
    nextId :: Int,
    executors :: Map ExecutorId ExecutorState
  }
  deriving stock (Generic)

newExecutorsState :: OsPath -> ExecutorsState
newExecutorsState tempDir =
  ExecutorsState {
    tempDir,
    nextId = 0,
    executors = []
  }
