-- | The state the worker keeps for its executors: one 'ExecutorRegistry' for its whole life,
-- holding an 'ManagedExecutor' for each running executor.
module Internal.Executors.Registry where

import Control.Concurrent.Async (Async)
import Data.Map (Map)
import Data.Text (Text)
import GHC.Generics (Generic)
import System.Exit (ExitCode)
import System.IO (Handle)
import System.OsPath (OsPath)
import System.Process.Typed (Process)
import Types.Api (ExecutorId, MemoryUsage)
import Types.Text (showText)

-- | The OS-level resources of an executor.
data ExecutorProcess =
  ExecutorProcess {
    process :: Process Handle () (),
    socket :: OsPath
  }
  deriving stock (Generic)

-- | Why an executor process never became ready.
data ExecutorProcessError =
  ExitedDuringStartup ExitCode
  |
  SpawnFailed Text
  |
  Cancelled
  deriving stock (Eq, Show)

displayExecutorProcessError :: ExecutorProcessError -> Text
displayExecutorProcessError = \case
  ExitedDuringStartup code -> "Executor exited during startup: " <> showText code
  SpawnFailed err -> "Executor could not be spawned: " <> err
  Cancelled -> "Executor watcher thread was cancelled"

-- | Resources and state for an executor.
data ManagedExecutor =
  ManagedExecutor {
    executor :: ExecutorProcess,
    thread :: Async (),
    -- | Last reported memory usage.
    --
    -- TODO should this not be the maxiumum?
    memory :: MemoryUsage
  }
  deriving stock (Generic)

-- | State for executor management in the main worker process.
data ExecutorRegistry =
  ExecutorRegistry {
    tempDir :: OsPath,
    nextId :: Int,
    executors :: Map ExecutorId ManagedExecutor
  }
  deriving stock (Generic)

newExecutorRegistry :: OsPath -> ExecutorRegistry
newExecutorRegistry tempDir =
  ExecutorRegistry {
    tempDir,
    nextId = 0,
    executors = []
  }
