-- | CLI entry point of the executor.
module Internal.Executor.Run where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race_)
import Control.Monad (forever)
import Control.Monad.Extra (whileM)
import Data.Functor (void)
import Internal.Executor.Evaluation (evaluateTask)
import Internal.Executor.Session (newExecutor)
import Internal.Executor.Status (ActiveCount, currentStatus, statusIntervalUs, trackActive, withActiveCount)
import Internal.State (newState)
import System.IO (hGetLine, hIsEOF, stdin)
import Types.Executor.Protocol (ExecutorEvent (..), ExecutorRequest (..))
import Types.Executor.Transport (ExecutorHandlers (..))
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

-- | Entry point of the worker's executor CLI mode.
runExecutor :: Settings -> (ExecutorHandlers -> IO ()) -> IO ()
runExecutor settings serve = do
  state <- newState settings
  executorState <- newExecutor
  withActiveCount \ active ->
    race_ awaitStdinEof $ serve ExecutorHandlers {
      events = statusEvents active,
      evaluate = \ ExecutorRequest {task} -> trackActive active (evaluateTask state executorState task)
    }
