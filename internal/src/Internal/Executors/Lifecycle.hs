-- | Lifecycle management for executor processes.
module Internal.Executors.Lifecycle where

import Control.Concurrent.Async (Async, cancel)
import Control.Concurrent.MVar (MVar, modifyMVar, readMVar)
import Control.Lens ((?~))
import Data.Function ((&))
import Data.Generics.Labels ()
import Data.Text (unpack)
import Internal.Error (throwText)
import Internal.Executors.Env (ExecutorsEnv (..), executorLens, lookupExecutor)
import Internal.Executors.Process (isRunning, spawnExecutorWith, stopExecutor, watchExecutor)
import Internal.State (readSettings)
import System.Environment (getExecutablePath)
import System.OsPath (OsPath, osp, (</>))
import System.OsPath.Extra (toOsPath)
import System.Timeout (timeout)
import Types.Api (ExecutorId (..), RequestId, memoryUsageZero)
import Types.Executor.Protocol (EvaluationResult, ExecutorTask, ExecutorsError (..))
import Types.Executor.Transport (ExecutorTransport (..))
import Internal.Executors.Registry (ExecutorProcess (..), ExecutorProcessError, ExecutorRegistry (..), ManagedExecutor (..), displayExecutorProcessError, emptyExecutorInventory)
import Types.Settings (Settings (..))
import Types.Text (showText)

-- | The file name of the socket of the executor with the given id, without directory.
-- The id is sanitized, since it is chosen by the client.
executorSocketName :: ExecutorId -> OsPath
executorSocketName executorId =
  [osp|executor-|] <> toOsPath (unpack executorId.text) <> [osp|.sock|]

-- | Launch a new executor with the given settings, without waiting for it to become ready.
-- The executor is watched with the given callback in the returned task, see 'spawnExecutorWith'.
spawnExecutor ::
  ExecutorRegistry ->
  Settings ->
  (ExecutorProcess -> IO ()) ->
  ExecutorId ->
  IO (Async (), MVar (Either ExecutorProcessError ExecutorProcess))
spawnExecutor ExecutorRegistry {tempDir} settings run executorId = do
  self <- getExecutablePath
  spawnExecutorWith self settings socket run
  where
    socket = tempDir </> executorSocketName executorId

-- | Look up or spawn an executor, replacing an existing one unless @canReuse@ returns 'True'.
--
-- A new process must become ready within the timeout interval, otherwise it is terminated and an error is thrown.
acquireExecutor :: (ManagedExecutor -> IO Bool) -> ExecutorsEnv -> ExecutorId -> IO ManagedExecutor
acquireExecutor canReuse env executorId =
  modifyMVar env.executors \ executors ->
    maybe (spawn executors) (reuse executors) (lookupExecutor executorId executors)
  where
    reuse executors state =
      canReuse state >>= \case
        True -> pure (executors, state)
        False -> stopExecutor state *> spawn executors

    spawn executors = do
      settings <- readSettings env.worker
      (thread, ready) <- spawnExecutor executors settings (watchExecutor env executorId) executorId
      timeout (1_000_000 * startupTimeout) (readMVar ready) >>= \case
        Nothing -> do
          cancel thread
          throwText ("Executor did not bind to its socket within " <> showText startupTimeout <> " seconds")
        Just (Left err) ->
          throwText (displayExecutorProcessError err)
        Just (Right executor) -> do
          let state = ManagedExecutor {executor, thread, inventory = emptyExecutorInventory, memory = memoryUsageZero}
          pure (executors & executorLens executorId ?~ state, state)

    startupTimeout = 4

-- | Replace the executor that a caller saw failing with a fresh process, even if it is still running.
--
-- If the registered executor is not the failed one, another task has replaced it already, so it is kept if it is
-- running, since stopping it would kill that task's evaluations.
respawnExecutor :: ExecutorsEnv -> ExecutorId -> ManagedExecutor -> IO ManagedExecutor
respawnExecutor env executorId failed =
  acquireExecutor reusable env executorId
  where
    reusable state
      | state.thread == failed.thread = pure False
      | otherwise = isRunning state

-- | Send a task to the executor with the given id, starting it if necessary.
-- If the executor can't be reached, it is respawned and the task is sent once more.
runInExecutor ::
  ExecutorsEnv ->
  ExecutorId ->
  RequestId ->
  ExecutorTask ->
  IO (Either ExecutorsError EvaluationResult)
runInExecutor env executorId requestId task =
  acquireExecutor isRunning env executorId >>= \ seen ->
    send seen >>= \case
      Left (Unreachable _) -> send =<< respawnExecutor env executorId seen
      first -> pure first
  where
    send state = env.transport.evaluate state.executor.socket requestId task
