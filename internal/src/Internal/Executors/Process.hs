-- | Logic for controlling executor processes.
module Internal.Executors.Process where

import Control.Concurrent.Async (Async, async, cancel, race)
import Control.Concurrent.MVar (MVar, newEmptyMVar, tryPutMVar)
import Control.Exception (IOException, catch, displayException, finally)
import Control.Monad (void)
import Data.Aeson (encodeFile)
import Data.Maybe (isNothing)
import Data.Text (Text, pack, unpack)
import Internal.Executors.Env (ExecutorsEnv (..))
import Internal.Watch (waitForPath)
import System.Directory.OsPath (removePathForcibly)
import System.OsPath.Extra (OsPath, fromOsPath, osp)
import System.Process.Typed (createPipe, getExitCode, getPid, proc, setStdin, waitExitCode, withProcessTerm)
import Types.Api (Event (..), ExecutorId)
import Types.Either (leftA)
import Types.Executor.Protocol (ExecutorEvent (..), OutputLine (..))
import Types.Executor.Transport (ExecutorTransport (..))
import Internal.Executors.Registry (ExecutorProcess (..), ExecutorProcessError (..), ManagedExecutor (..))
import Types.Log (TraceId (..))
import Types.Settings (Settings (..))

-- | Wrap RTS options in @+RTS ... -RTS@, or nothing if there are none.
rtsArgs :: [String] -> [String]
rtsArgs = \case
  [] -> []
  opts -> ["+RTS"] ++ opts ++ ["-RTS"]

-- | Launch the given executable as an executor on the given socket path, with the RTS options from the settings.
--
-- The settings are written to a JSON file next to the socket, which the executor reads on startup (@--settings@).
--
-- Once the socket appears, the process resources are written to the returned 'MVar' and the consumer action is executed.
-- 'withProcessTerm' guarantees that the process is killed when the thread is cancelled or the action returns.
--
-- The name prefixes the executor's log files, and the trace id places them in the build's log directory.
spawnExecutorWith ::
  FilePath ->
  Settings ->
  Text ->
  Maybe TraceId ->
  OsPath ->
  (ExecutorProcess -> IO ()) ->
  IO (Async (), MVar (Either ExecutorProcessError ExecutorProcess))
spawnExecutorWith exe settings name traceId socket use = do
  removePathForcibly socket
  encodeFile (fromOsPath settingsFile) settings
  ready <- newEmptyMVar
  thread <- async (finally (runProcess ready) (cleanup ready))
  pure (thread, ready)
  where
    runProcess ready =
      catch @IOException (withProcessTerm (setStdin createPipe (proc exe args)) (runConsumer ready)) \ err ->
        failed ready (SpawnFailed (pack (displayException err)))

    -- Terminate when the either process exited or the consumer returned.
    -- In the former case, report an error.
    runConsumer ready process =
      race (waitExitCode process) (start ready process) >>= leftA \ code ->
        failed ready (ExitedDuringStartup code)

    -- Store the process resources in the MVar to make it available to the caller.
    start ready process = do
      waitForPath socket
      removePathForcibly settingsFile
      let executor = ExecutorProcess {process, socket}
      void (tryPutMVar ready (Right executor))
      use executor

    cleanup ready = failed ready Cancelled *> removePathForcibly settingsFile

    failed ready = void . tryPutMVar ready . Left

    -- TODO maybe take the directory instead of appending to the full socket path
    settingsFile = socket <> [osp|.settings.json|]

    args =
      ["executor", "--socket", fromOsPath socket, "--name", unpack name, "--settings", fromOsPath settingsFile]
      ++
      foldMap (\ (TraceId traceString) -> ["--trace-id", traceString]) traceId
      ++
      rtsArgs settings.executorRts

isRunning :: ManagedExecutor -> IO Bool
isRunning executor =
  isNothing <$> getExitCode executor.executor.process

-- | Cancel the executor thread, which terminates the process, and remove its socket.
stopExecutor :: ManagedExecutor -> IO ()
stopExecutor executor = do
  cancel executor.thread
  removePathForcibly executor.executor.socket

-- | Run the event stream subscriber for an executor, transform received 'ExecutorEvent's to 'Event' and publish them
-- with the provided callback.
--
-- When the executor's stream terminates or the watcher is cancelled, publish 'ExecutorGone'.
watchExecutor :: ExecutorsEnv -> ExecutorId -> ExecutorProcess -> IO ()
watchExecutor ExecutorsEnv {publishEvent, transport, logger} executor ExecutorProcess {process, socket} = do
  pid <- fmap fromIntegral <$> getPid process
  finally (streamEvents pid) (publishEvent ExecutorGone {executor})
  where
    streamEvents pid =
      transport.events logger socket \case
        StatusEvent status ->
          publishEvent ExecutorUpdate {executor, pid, status}
        OutputEvent OutputLine {task, stream, line} ->
          publishEvent ExecutorOutput {executor, task, stream, line}
