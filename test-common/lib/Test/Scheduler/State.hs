-- | Basic queries and transitions on 'SchedulerState' that are shared by the active and pending task pools.
module Test.Scheduler.State where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import Test.Data.Scheduler (
  Activation (..),
  Phase (..),
  Resolution (..),
  SchedulerDecision (..),
  SchedulerState (..),
  TaskResult (..),
  )
import Test.Scheduler.Decision (Traced, traceDecision)

-- | The state of a scheduler that has not processed any request yet.
initialSchedulerState :: ext -> SchedulerState key task f ext
initialSchedulerState initialExt =
  SchedulerState {
    unsatisfied = Map.empty,
    ready = [],
    pending = Map.empty,
    completed = Map.empty,
    accepted = Map.empty,
    activeCount = 0,
    failures = Map.empty,
    resolutions = Map.empty,
    generation = 0,
    ext = initialExt
  }

-- | The keys that a new task may consider to be satisfied dependencies.
-- These are the completed keys without the accepted keys.
-- A completed key can be accepted again when it is found to be stale.
satisfiedKeys :: Ord (key 'Resolved) => SchedulerState key task f ext -> Set (key 'Resolved)
satisfiedKeys state =
  Set.difference (Map.keysSet state.completed) (Map.keysSet state.accepted)

-- | Start a new generation.
-- Called once per external request.
bumpGeneration ::
  SchedulerState key task f ext ->
  Traced key (SchedulerState key task f ext)
bumpGeneration state = do
  traceDecision (DecisionGeneration generation)
  pure state {generation}
  where
    generation = succ state.generation

-- | Decide whether a resolution entry justifies activating its resolved key.
--
-- A key that is in flight is never dispatched twice.
-- Otherwise, the entry must be newer than the last run of the key.
activation ::
  Ord (key 'Resolved) =>
  Resolution key ->
  SchedulerState key task f ext ->
  Activation
activation resolution state
  | Just g <- Map.lookup resolution.key state.accepted = SkipInFlight g
  | Just g <- Map.lookup resolution.key state.completed
  , resolution.computedAt <= g
  = SkipUpToDate g
  | otherwise = ActivateNow

-- | Move all unsatisfied tasks with empty dep sets to the ready list.
promoteReady ::
  SchedulerState key task f ext ->
  SchedulerState key task f ext
promoteReady state =
  state {unsatisfied, ready = state.ready ++ (fst <$> Map.elems readyNow)}
  where
    (readyNow, unsatisfied) = Map.partition (null . snd) state.unsatisfied

-- | Record a task result, release its job slot and update the dependency sets.
recordResult ::
  Ord (key 'Resolved) =>
  key 'Resolved ->
  TaskResult f ->
  SchedulerState key task f ext ->
  Traced key (SchedulerState key task f ext)
recordResult key result state = do
  traceDecision (DecisionCompleted key generation)
  pure $ promoteReady state {
    -- The completion carries the generation the task was activated in.
    completed = Map.insert key generation state.completed,
    -- The key is only deduplicated while it is in flight.
    accepted = Map.delete key state.accepted,
    -- A success clears an earlier failure of the same key.
    failures = case result of
      TaskSuccess _ -> Map.delete key state.failures
      TaskFailed f -> Map.insert key f state.failures,
    unsatisfied = Map.map (fmap (Set.delete key)) state.unsatisfied,
    activeCount = state.activeCount - 1
  }
  where
    generation = Map.findWithDefault state.generation key state.accepted
