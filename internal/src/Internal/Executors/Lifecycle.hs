-- | Lifecycle management for executor processes.
module Internal.Executors.Lifecycle where

import Control.Concurrent.Async (Async, cancel)
import Control.Concurrent.MVar (MVar, modifyMVar, readMVar)
import Data.Function ((&))
import Control.Lens ((?~))
import Data.Generics.Labels ()
import Data.Char (isAlphaNum, isAscii, ord)
import Data.Text (Text, unpack)
import Data.Text qualified as Text
import Text.Printf (printf)
import Internal.Error (throwText)
import Internal.Executors.Env (ExecutorsEnv (..), executorLens, lookupExecutor)
import Internal.Executors.Process (isRunning, spawnExecutorWith, stopExecutor, watchExecutor)
import Internal.State (readSettings)
import System.Environment (getExecutablePath)
import System.OsPath (OsPath, addExtension, osp, (</>))
import System.OsPath.Extra (toOsPath)
import System.Timeout (timeout)
import Types.Api (ExecutorId (..), RequestId, memoryUsageZero)
import Types.Executor.Protocol (ExecutorTask, ExecutorsError (..))
import Types.Executor.Transport (ExecutorTransport (..))
import Internal.Executors.Registry (ExecutorProcess (..), ExecutorProcessError, ExecutorRegistry (..), ManagedExecutor (..), displayExecutorProcessError)
import Types.Settings (Settings (..))
import Types.Text (showText)

-- | Escape the characters of a client-chosen id that are not safe in a file name, like path separators.
--
-- Escapes are written as @%HEX;@, including for @%@ itself, so that distinct ids never share a file name.
escapeFileName :: Text -> Text
escapeFileName =
  Text.concatMap \ c ->
    if isSafe c then Text.singleton c else Text.pack (printf "%%%x;" (ord c))
  where
    isSafe c = isAscii c && isAlphaNum c || elem c ("-_." :: String)

-- | The name of the executor with the given id, which is the base name of its socket and the prefix of its log files.
executorName :: ExecutorId -> Text
executorName executorId =
  "executor-" <> escapeFileName executorId.text

-- | The file name of the socket of the executor with the given id, without directory.
executorSocketName :: ExecutorId -> OsPath
executorSocketName executorId =
  addExtension (toOsPath (unpack (executorName executorId))) [osp|sock|]

-- | Launch a new executor with the given settings, without waiting for it to become ready.
-- The executor is watched with the given callback in the returned task, see 'spawnExecutorWith'.
spawnExecutor ::
  ExecutorRegistry ->
  Settings ->
  (ExecutorProcess -> IO ()) ->
  ExecutorId ->
  IO (Async (), MVar (Either ExecutorProcessError ExecutorProcess))
spawnExecutor ExecutorRegistry {tempDir, traceId} settings run executorId = do
  self <- getExecutablePath
  spawnExecutorWith self settings (executorName executorId) traceId socket run
  where
    socket = tempDir </> executorSocketName executorId

-- | The condition under which an existing executor is reused instead of spawning a new one.
data ReuseExecutor =
  -- | Reuse if the process is running.
  ReuseIfRunning
  |
  -- | Reuse if the process is running and isn't the given failed one.
  -- A concurrent task may have replaced it already, in which case the replacement must not be stopped.
  ReuseReplaces ManagedExecutor

-- | Whether an executor may be reused under the given condition.
canReuse :: ReuseExecutor -> ManagedExecutor -> IO Bool
canReuse = \case
  ReuseIfRunning -> isRunning
  ReuseReplaces failed -> \ state ->
    if state.thread == failed.thread then pure False else isRunning state

-- | Get an executor, spawning one if needed.
--
-- Lookup and spawn happen under the executors lock, so concurrent tasks share one process.
--
-- A new process must bind its socket within the startup timeout, otherwise it is stopped and an error is thrown.
--
-- Caveat: Spawning happens while the lock is held, so a slow start blocks tasks for all other executors.
acquireExecutor :: ReuseExecutor -> ExecutorsEnv -> ExecutorId -> IO ManagedExecutor
acquireExecutor reuseMode env executorId =
  modifyMVar env.executors \ executors -> do
    state <- maybe (spawn executors) (reuse executors) (lookupExecutor executorId executors)
    pure (executors & executorLens executorId ?~ state, state)
  where
    reuse executors state =
      canReuse reuseMode state >>= \case
        True -> pure state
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
        Just (Right executor) ->
          pure ManagedExecutor {executor, thread, memory = memoryUsageZero}

    startupTimeout = 4

-- | Replace a failed executor with a new process, or use the replacement if another task has already created one.
respawnExecutor :: ExecutorsEnv -> ExecutorId -> ManagedExecutor -> IO ManagedExecutor
respawnExecutor env executorId failed =
  acquireExecutor (ReuseReplaces failed) env executorId

-- | Whether the executor must be replaced because it is unreachable.
needsRespawn :: Either ExecutorsError a -> Bool
needsRespawn = \case
  Left (Unreachable _) -> True
  _ -> False

-- | Send a task to an executor, spawning it if needed.
--
-- The executor decides what it has to load, since tasks carry everything they need, so tasks may run concurrently
-- and in any order.
--
-- An unreachable executor is replaced and the task is retried once.
runInExecutor ::
  ExecutorsEnv ->
  ExecutorId ->
  RequestId ->
  ExecutorTask a ->
  IO (Either ExecutorsError a)
runInExecutor env executorId requestId task =
  attempt ReuseIfRunning >>= \case
    (Just failed, _) -> snd <$> attempt (ReuseReplaces failed)
    (Nothing, result) -> pure result
  where
    attempt reuse = do
      incarnation <- acquireExecutor reuse env executorId
      let ExecutorTransport {evaluate} = env.transport
      result <- evaluate incarnation.executor.socket requestId task
      pure (if needsRespawn result then Just incarnation else Nothing, result)
