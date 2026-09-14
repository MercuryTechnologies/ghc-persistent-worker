-- | Scheduler lifecycle for the standalone GHC server: creating builds, submitting batches and awaiting results.
module GhcServer.Build (
  -- * Build lifecycle
  Build (..),
  newBuild,
  scheduleBatch,
  awaitBuild,
  stopBuild,
  runBuild,
  newBuildState,
  -- * Re-exports
  BuildResult (..),
) where

import Control.Concurrent.Async (Async, cancel, link)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, swapMVar)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar)
import Data.Foldable (traverse_)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Void (Void)
import GHC.Utils.Outputable (text)
import GhcServer.Build.Classify (
  BuildResult (..),
  classifyBuildRequest,
  collectBuildResult,
  requestFailures,
  scopeFailures,
  )
import GhcServer.Build.Diff (commitDigests)
import GhcServer.Build.Propagate (dispatchTask, propagateCompletion)
import GhcServer.Build.Schedule (
  BuildExt (..),
  BuildStatus,
  ModuleKey (..),
  TaskKey (..),
  emptyBuildExt,
  )
import GhcServer.Cache (mkBuildCache)
import GhcServer.Data.BuildEnv (BuildEnv (..))
import GhcServer.Data.Request (ScheduleRequest)
import Internal.State (newState)
import Prelude hiding (log)
import Test.Data.Scheduler (
  Handlers (..),
  SchedulerDecision,
  SchedulerEnv (..),
  SchedulerResources (..),
  SchedulerState (..),
  )
import Test.Scheduler (awaitIdle, newSchedulerState, runScheduler, submitRequest)
import Test.Scheduler.Invariants (schedulerInvariantViolations)
import Types.Api (UnitName)
import Types.Log (Logger (..))
import Types.Settings (Settings)
import Types.State (WorkerState)

-- | Shared state for a build session, supporting multiple batches.
data Build =
  Build {
    scheduler :: SchedulerResources ScheduleRequest TaskKey BuildStatus String BuildExt,
    thread :: Async Void,
    -- | The environment, retained for digest commits at batch completion.
    env :: BuildEnv,
    -- | Serializes the digest commits of concurrent 'awaitBuild' calls.
    -- Concurrent writes to the same digest file fail with a file locking error.
    --
    -- Holds the units covered by the most recent commit, which a call that finds nothing newly classified
    -- (because a concurrent call just committed the same batch) reports on as well.
    commitLock :: MVar (Set UnitName),
    -- | Number of requests whose scheduling and awaiting is still in flight.
    -- The scheduler queue has only fully drained when this is zero.
    inFlight :: TVar Int
  }

-- | Create a new build session.
--
-- Starts the scheduler loop in a background thread.
--
-- @trace@ is invoked for every scheduler decision, in chronological order.
newBuild :: (SchedulerDecision TaskKey -> IO ()) -> Int -> Int -> BuildEnv -> IO Build
newBuild trace maxJobs taskTimeout buildEnv = do
  let cache = mkBuildCache buildEnv.outputDir buildEnv.project
  scheduler <- newSchedulerState emptyBuildExt
  let
    env = SchedulerEnv {
      maxJobs,
      handlers = Handlers {
        dispatch = dispatchTask buildEnv,
        classify = classifyBuildRequest buildEnv,
        propagate = propagateCompletion cache buildEnv,
        requestFailure = requestFailures buildEnv,
        reportDecision = trace
      },
      taskTimeout,
      mkFailure = id,
      continueOnFailure = True
    }
  thread <- runScheduler env scheduler
  -- The loop is not awaited by anyone, so a crash would otherwise go unnoticed.
  link thread
  commitLock <- newMVar Set.empty
  inFlight <- newTVarIO 0
  pure Build {scheduler, thread, env = buildEnv, commitLock, inFlight}

-- | Submit a batch of build requests to the scheduler.  Non-blocking.
scheduleBatch :: Build -> ScheduleRequest -> IO ()
scheduleBatch cb request =
  submitRequest cb.scheduler request

-- | Wait for all submitted tasks to complete, then collect results.
--
-- After the batch drains, this commits the digest records of the units classified since the previous commit and
-- consumes their diffs, so that later requests for other units neither rewrite their records nor report their
-- failures.
awaitBuild :: Build -> IO BuildResult
awaitBuild cb = do
  state@SchedulerState {completed, failures, ext} <- atomically do
    awaitIdle cb.scheduler
    readTVar cb.scheduler.state
  reportInvariantViolations cb.env.log (schedulerInvariantViolations state)
  modifyMVar cb.commitLock \ previous -> do
    diffs <- swapMVar cb.env.diff Map.empty
    let
      scope
        | Map.null diffs = previous
        | otherwise = Map.keysSet diffs
      metaFailedUnits = Set.fromList [name | MetaTask name <- Map.keys failures]
      compiledModules = Set.fromList
        [ ModuleKey {unit, name}
        | key@(ResolvedModule unit name) <- Map.keys completed
        , not (Map.member key failures)
        ]
    commitDigests diffs metaFailedUnits ext.moduleMap compiledModules ext.stale
    pure (scope, collectBuildResult (scopeFailures cb.env.project scope failures))

-- | Log every scheduler-state invariant violation found for the batch that just drained.
--
-- These indicate a scheduler bug, not a build failure.
reportInvariantViolations :: Logger -> [String] -> IO ()
reportInvariantViolations log =
  traverse_ (log.fatal . text . ("scheduler invariant violation: " ++))

-- | Wait for all submitted tasks, collect results, and cancel the scheduler thread.
--
-- Use this for one-shot builds to avoid leaking the background thread.
stopBuild :: Build -> IO BuildResult
stopBuild cb = do
  result <- awaitBuild cb
  cancel cb.thread
  pure result

-- | Run a one-shot build: submit one batch, wait for completion and cancel the scheduler thread.
runBuild :: Int -> Int -> BuildEnv -> ScheduleRequest -> IO BuildResult
runBuild maxJobs taskTimeout env schedule = do
  cb <- newBuild (\ _ -> pure ()) maxJobs taskTimeout env
  scheduleBatch cb schedule
  stopBuild cb

-- | Create a fresh 'WorkerState' for use with 'runBuild'.
newBuildState :: Settings -> IO (MVar WorkerState)
newBuildState = newState
