module Types.Executors.Process where

import Data.Text (Text)
import GHC.Generics (Generic)
import System.Exit (ExitCode)
import System.IO (Handle)
import System.OsPath (OsPath)
import System.Process.Typed (Process)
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
