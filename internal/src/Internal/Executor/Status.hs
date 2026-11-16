-- | Executor instrumentation data used to publish periodic status updates.
module Internal.Executor.Status where

import Control.Exception (bracket_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Internal.Memory (memoryUsage)
import Types.Api (ExecutorStatus (..))

-- | The number of evaluations that are currently running.
newtype ActiveCount = ActiveCount (IORef Int)

-- | Allocate the counter for the duration of the callback.
withActiveCount :: (ActiveCount -> IO a) -> IO a
withActiveCount use = do
  counter <- newIORef 0
  use (ActiveCount counter)

-- | Read the number of currently running evaluations.
activeCount :: ActiveCount -> IO Int
activeCount (ActiveCount counter) = readIORef counter

-- | Count an evaluation as running while the action runs.
trackActive :: ActiveCount -> IO a -> IO a
trackActive (ActiveCount counter) =
  bracket_ (bump 1) (bump (-1))
  where
    bump n = atomicModifyIORef' counter \ count -> (count + n, ())

-- | Interval between two status snapshots published by 'statusEvents', in microseconds.
statusIntervalUs :: Int
statusIntervalUs = 1_000_000

-- | Snapshot the executor's memory usage and its number of active evaluations.
currentStatus :: ActiveCount -> IO ExecutorStatus
currentStatus active = do
  activeTasks <- activeCount active
  memory <- memoryUsage
  pure ExecutorStatus {memory, activeTasks}
