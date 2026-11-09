-- | CLI entry point of the executor.
module Internal.Executor.Run where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race_)
import Control.Monad (forever)
import Control.Monad.Extra (whileM)
import Data.Functor (void)
import Data.Text (Text)
import Internal.Executor.Evaluation (evaluateTask, executorLogger)
import Internal.Executor.Session (newExecutor)
import Internal.Executor.Status (
  ActiveCount,
  currentStatus,
  statusIntervalUs,
  trackActive,
  withActiveCount,
  )
import Internal.State (newState)
import System.IO (hGetLine, hIsEOF, stdin)
import Types.Executor.Protocol (ExecutorEvent (..), ExecutorTask)
import Types.Executor.Transport (ExecutorHandlers (..))
import Types.Log (TraceId)
import Types.Settings (Settings)

-- | Produce the events of the executor's @Events@ stream.
--
-- Publishes a 'StatusEvent' with the current status every second.
statusEvents :: ActiveCount -> (ExecutorEvent -> IO ()) -> IO ()
statusEvents active send =
  forever do
    status <- currentStatus active
    send (StatusEvent status)
    threadDelay statusIntervalUs

-- | Block until stdin is closed.
-- This ensures that the executor terminates even when the main process is killed with @sigKILL@.
awaitStdinEof :: IO ()
awaitStdinEof =
  whileM do
    void $ hGetLine stdin
    not <$> hIsEOF stdin

-- | Serve tasks with the transport until stdin is closed, evaluating them with the handler.
serveTasks ::
  (ExecutorHandlers -> IO ()) ->
  (forall a . ExecutorTask a -> IO a) ->
  IO ()
serveTasks serve handle =
  withActiveCount \ active ->
    race_ awaitStdinEof $ serve ExecutorHandlers {
      events = statusEvents active,
      evaluate = \ _ task -> trackActive active (handle task)
    }

-- | Entry point of the worker's @executor@ CLI mode.
--
-- Evaluates tasks in a worker state created from the settings, see 'serveTasks'.
-- The name prefixes the executor's log files, and the trace id selects the build's log directory.
runExecutor :: Settings -> Text -> Maybe TraceId -> (ExecutorHandlers -> IO ()) -> IO ()
runExecutor settings name traceId serve = do
  state <- newState settings
  executorState <- newExecutor
  serveTasks serve \ task -> do
    logger <- executorLogger name traceId state
    evaluateTask logger state executorState task
