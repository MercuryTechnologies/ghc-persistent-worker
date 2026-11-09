-- | The state the worker keeps for its executors: one 'ExecutorRegistry' for its whole life,
-- holding a 'ManagedExecutor' for each running executor.
module Internal.Executors.Registry where

import Control.Concurrent.Async (Async)
import Data.Map (Map)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Fingerprint (Fingerprint)
import GHC.Generics (Generic)
import System.Exit (ExitCode)
import System.IO (Handle)
import System.OsPath (OsPath)
import System.Process.Typed (Process)
import Types.Api (ExecutorId, MemoryUsage)
import Types.Log (TraceId)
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

-- | The modification time and size of a file.
-- If both are unchanged, the cached content hash is reused.
-- The size catches rewrites within the granularity of the modification time.
data FileStamp =
  FileStamp {
    modified :: UTCTime,
    size :: Integer
  }
  deriving stock (Eq, Show)

-- | Bytecode file hashes, shared by all executors.
-- The stamp avoids reading the file to recompute the fingerprint when it is unchanged.
type GbcHashes = Map OsPath (FileStamp, Fingerprint)

-- | The worker's resources and statistics for an executor process.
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

-- | The executors managed by the main worker process, with the data shared between them.
data ExecutorRegistry =
  ExecutorRegistry {
    tempDir :: OsPath,
    nextId :: Int,
    executors :: Map ExecutorId ManagedExecutor,
    -- | The build whose log directory the executors write to, if known.
    traceId :: Maybe TraceId,
    -- | Bytecode file hashes, shared by all executors.
    hashes :: GbcHashes
  }
  deriving stock (Generic)

newExecutorRegistry :: OsPath -> ExecutorRegistry
newExecutorRegistry tempDir =
  ExecutorRegistry {
    tempDir,
    nextId = 0,
    executors = [],
    traceId = Nothing,
    hashes = []
  }
