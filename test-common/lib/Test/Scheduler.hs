-- | Generic concurrent scheduler with inbox-based architecture.
--
-- External clients submit work via 'submitRequest'.
-- The scheduler loop classifies requests into tasks, respects dependency ordering, and dispatches ready tasks up to
-- a configurable concurrency limit.
--
-- Tasks exist in two pools:
--
-- * Active, which is unsatisfied or ready, and participates in dependency tracking and dispatch.
-- * Pending, which is invisible to 'awaitIdle' and activated once a resolution entry exists.
--
-- On task completion, the 'propagate' callback lets the build layer apply domain-specific effects.
module Test.Scheduler where

import Control.Concurrent.Async (Async, async)
import Control.Concurrent.STM (
  STM,
  atomically,
  check,
  isEmptyTQueue,
  modifyTVar',
  newTQueueIO,
  newTVarIO,
  readTQueue,
  readTVar,
  readTVarIO,
  writeTQueue,
  )
import Control.Concurrent.STM.TQueue (peekTQueue)
import Control.Exception (IOException, catch, displayException)
import Control.Monad (forever, (>=>))
import Data.Foldable (traverse_)
import qualified Data.Map.Strict as Map
import Data.Void (Void)
import Test.Data.Scheduler (
  Handlers (..),
  OrdKey,
  Phase (..),
  Propagated (..),
  SchedulerEnv (..),
  SchedulerEvent (..),
  SchedulerResources (..),
  SchedulerState (..),
  TaskResult (..),
  )
import Test.Scheduler.Active (enqueueTasks)
import Test.Scheduler.Decision (Traced, modifyTraced)
import Test.Scheduler.Dispatch (fillSlots)
import Test.Scheduler.Pending (addResolutions, enqueuePending)
import Test.Scheduler.State (bumpGeneration, initialSchedulerState, recordResult)

-- | Apply the outcome of the 'propagate' handler to the scheduler state.
applyPropagated ::
  OrdKey key =>
  key 'Resolved ->
  Propagated key f ext ->
  SchedulerState key task f ext ->
  Traced key (SchedulerState key task f ext)
applyPropagated key propagated state =
  addResolutions propagated.newResolutions state {ext = propagated.newExt} >>= recordResult key propagated.result

-- | Handle a single event: classify inbox tasks or record completions.
processEvent ::
  OrdKey key =>
  SchedulerEnv request key task f ext ->
  SchedulerResources request key task f ext ->
  SchedulerEvent request key f ->
  IO ()
processEvent env resources = \case
  RequestEvent req -> do
    (activeTasks, pendingTasks) <- env.handlers.classify req
    decisions <- atomically do
      modifyTraced resources.state (bumpGeneration >=> enqueueTasks activeTasks >=> enqueuePending pendingTasks)
    traverse_ env.handlers.reportDecision decisions
  CompletionEvent key result -> do
    propagated <- env.handlers.propagate key result =<< readTVarIO resources.state
    decisions <- atomically do
      modifyTraced resources.state (applyPropagated key propagated)
    traverse_ env.handlers.reportDecision decisions

-- | Record the failure of an event whose processing threw, so that the loop can drop the event and go on.
--
-- A request has no task of its own, so the 'requestFailure' handler decides which keys to mark as failed.
-- A completion is recorded as a failed task.
processEventFailure ::
  OrdKey key =>
  SchedulerEnv request key task f ext ->
  SchedulerResources request key task f ext ->
  SchedulerEvent request key f ->
  IOException ->
  IO ()
processEventFailure env resources event exc = case event of
  RequestEvent req ->
    atomically $ modifyTVar' resources.state \ state ->
      state {failures = Map.union (Map.fromList (env.handlers.requestFailure req failure)) state.failures}
  CompletionEvent key _ -> do
    state <- readTVarIO resources.state
    let propagated = Propagated {result = TaskFailed failure, newExt = state.ext, newResolutions = Map.empty}
    decisions <- atomically do
      modifyTraced resources.state (applyPropagated key propagated)
    traverse_ env.handlers.reportDecision decisions
  where
    failure = env.mkFailure ("Scheduler failed to process event: " ++ displayException exc)

-- | Main scheduler loop. Reads one event at a time, processes it and dispatches ready tasks.
--
-- Synchronous exceptions from the handlers are recorded as failures, since the event would otherwise stay at the
-- head of the queue and block 'awaitIdle' forever.
schedulerLoop ::
  OrdKey key =>
  SchedulerEnv request key task f ext ->
  SchedulerResources request key task f ext ->
  IO Void
schedulerLoop env resources =
  forever do
    fillSlots env resources
    event <- atomically do
      peekTQueue resources.events
    catch (processEvent env resources event) (processEventFailure env resources event)
    atomically do
      readTQueue resources.events

-- API -------------------------------------------------------------------

-- | Start the scheduler loop in a background thread.
runScheduler ::
  OrdKey key =>
  SchedulerEnv request key task f ext ->
  SchedulerResources request key task f ext ->
  IO (Async Void)
runScheduler env resources =
  async (schedulerLoop env resources)

newSchedulerState :: ext -> IO (SchedulerResources request key task f ext)
newSchedulerState initialExt = do
  events <- newTQueueIO
  state <- newTVarIO (initialSchedulerState initialExt)
  pure SchedulerResources {events, state}

submitRequest :: SchedulerResources request key task f ext -> request -> IO ()
submitRequest resources request =
  atomically (writeTQueue resources.events (RequestEvent request))

-- | Block until the scheduler is idle.
-- That means no active, ready or unsatisfied tasks, and no pending events in the queue.
-- Pending tasks are not active work.
awaitIdle :: SchedulerResources request key task f ext -> STM ()
awaitIdle resources = do
  empty <- isEmptyTQueue resources.events
  check empty
  state <- readTVar resources.state
  check (state.activeCount == 0 && null state.ready && Map.null state.unsatisfied)
