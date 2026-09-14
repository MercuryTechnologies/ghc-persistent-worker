-- | The pending task pool and its promotion to active tasks via resolution entries.
module Test.Scheduler.Pending where

import Control.Monad (foldM)
import Data.Foldable (foldrM, traverse_)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Set (Set)
import Test.Data.Scheduler (
  Activation (..),
  OrdKey,
  Phase (..),
  Resolution (..),
  SchedulerDecision (..),
  SchedulerState (..),
  Task (..),
  )
import Test.Scheduler.Decision (Traced, traceDecision)
import Test.Scheduler.State (activation, promoteReady, satisfiedKeys)

-- | Update the state with a pending task.
--
-- If the task is enabled and already has a resolution, it is resolved immediately.
-- If the key is already pending, the @enabled@ flags are combined with OR.
-- Otherwise, the task is inserted as a new pending task.
insertPending ::
  OrdKey key =>
  Task key 'Pending task ->
  SchedulerState key task f ext ->
  Traced key (SchedulerState key task f ext)
insertPending task state =
  promoteIfResolved inserted
  where
    promoteIfResolved =
      if resolved
      then promote (Set.singleton task.key)
      else pure

    resolved = task.enabled && Map.member task.key state.resolutions
  
    inserted = state {pending = Map.insertWith mergeTask task.key task state.pending}

    mergeTask new old = old {enabled = old.enabled || new.enabled}

-- | Insert tasks into the pending pool.
enqueuePending ::
  OrdKey key =>
  [Task key 'Pending task] ->
  SchedulerState key task f ext ->
  Traced key (SchedulerState key task f ext)
enqueuePending tasks state =
  foldrM insertPending state tasks

-- | The resolved keys that will be activated by promoting the given closure of pending keys.
--
-- Computed from the state before any key of the closure is processed, so that it does not
-- depend on the order in which 'promote' visits them.
activatingKeys ::
  OrdKey key =>
  Set (key 'Pending) ->
  SchedulerState key task f ext ->
  Set (key 'Resolved)
activatingKeys closure state =
  Set.fromList [
    resolution.key
    | key <- Set.toList closure
    , Map.member key state.pending
    , Just resolution <- [Map.lookup key state.resolutions]
    , ActivateNow <- [activation resolution state]
  ]

-- | The transitive closure of pending keys reachable from the given seeds via resolution
-- dependencies, restricted to keys in the pending pool.
pendingClosure ::
  OrdKey key =>
  Set (key 'Pending) ->
  SchedulerState key task f ext ->
  Set (key 'Pending)
pendingClosure seeds state =
  explore seeds (Set.toList seeds)
  where
    explore visited = \case
      []  -> visited
      (key : ks) ->
        explore (Set.union visited new) (Set.toList new ++ ks)
        where
          new = Set.filter isPending (Set.difference (resolutionDeps key) visited)

    resolutionDeps key = maybe Set.empty (.deps) (Map.lookup key state.resolutions)

    isPending key = Map.member key state.pending

-- | Promote keys from the pending pool to unsatisfied, transitively through dependencies.
--
-- A pending key is moved to unsatisfied if the pool contains its task and 'resolutions' has an entry for it.
-- Pending deps are converted to resolved keys via 'resolutions' and placed in the unsatisfied dep set.
-- Pending deps that are still in the pool are promoted as well.
--
-- The closure of promoted keys and the set of keys that activate are computed before any key is resolved.
-- This makes the unmet dependencies independent of the order in which the closure is visited.
promote ::
  OrdKey key =>
  Set (key 'Pending) ->
  SchedulerState key task f ext ->
  Traced key (SchedulerState key task f ext)
promote keys state =
  promoteReady <$> foldM resolveIfPossible state (Set.toList closure)
  where
    resolveIfPossible z key = fromMaybe (pure z) (resolveTask activatingTogether key z)

    activatingTogether = activatingKeys closure state

    closure = pendingClosure keys state

resolveWith ::
  OrdKey key =>
  Set (key 'Resolved) ->
  key 'Pending ->
  SchedulerState key task f ext ->
  Task key 'Pending task ->
  Resolution key ->
  Traced key (SchedulerState key task f ext)
resolveWith batch key state task resolution =
  case activation resolution state of
    ActivateNow -> activate
    SkipInFlight g -> withoutPending <$ traceDecision (DecisionDeduped resolution.key g)
    SkipUpToDate g -> state <$ traceDecision (DecisionUpToDate resolution.key resolution.computedAt g)
  where
    activate = do
      traceDecision (DecisionActivated resolution.key state.generation)
      pure withoutPending {
        unsatisfied = Map.insert resolution.key (resolvedTask, unmetDeps) state.unsatisfied,
        accepted = Map.insert resolution.key state.generation state.accepted
      }

    resolvedTask = Task {key = resolution.key, deps = allDeps, enabled = task.enabled, value = task.value}

    unmetDeps = Set.difference allDeps satisfiedOutsideBatch

    allDeps = Set.union task.deps resolvedPendingDeps

    -- Deps without a resolution are dropped.
    resolvedPendingDeps = Set.fromList (mapMaybe resolvedKey (Set.toList resolution.deps))

    resolvedKey pk = (.key) <$> Map.lookup pk state.resolutions

    satisfiedOutsideBatch = Set.difference (satisfiedKeys state) batch

    withoutPending = state {pending = Map.delete key state.pending}


-- | Try to resolve a single pending task using 'resolutions' from state.
--
-- Returns 'Nothing' if the key is not pending or has no resolution entry.
--
-- @batch@ is the set of resolved keys that are activated together with this one.
-- Those count as unmet dependencies even if they carry a stale completion record.
-- Otherwise, whether a dependent waits for its dependency would depend on the visiting order.
--
-- A deduped key is removed from the pending pool.
-- An up-to-date key stays pending, so that a later generation can still activate it.
resolveTask ::
  OrdKey key =>
  Set (key 'Resolved) ->
  key 'Pending ->
  SchedulerState key task f ext ->
  Maybe (Traced key (SchedulerState key task f ext))
resolveTask batch key state =
  resolveWith batch key state <$> Map.lookup key state.pending <*> Map.lookup key state.resolutions

-- | Promote all pending tasks that are enabled and have an entry in 'resolutions'.
--
-- Promotion is transitive through dependencies.
promoteEnabled ::
  OrdKey key =>
  SchedulerState key task f ext ->
  Traced key (SchedulerState key task f ext)
promoteEnabled state =
  promote enabledKeys state
  where
    enabledKeys = Set.fromList
      [
        key
        | (key, task) <- Map.toList state.pending
        , task.enabled
        , Map.member key state.resolutions
      ]

-- | Merge new resolution entries into state and promote eligible pending tasks.
--
-- Entries are stamped with the current generation.
-- Supplying an entry for a key therefore marks it as stale.
addResolutions ::
  OrdKey key =>
  Map (key 'Pending) (key 'Resolved, Set (key 'Pending)) ->
  SchedulerState key task f ext ->
  Traced key (SchedulerState key task f ext)
addResolutions newResolutions state = do
  traverse_ recordDecision (Map.keys newResolutions)
  promoteEnabled state {resolutions = Map.union stamped state.resolutions}
  where
    -- 'Map.union' is left-biased, so the freshly stamped entries replace older ones.
    stamped = Map.map stamp newResolutions
    stamp (key, deps) = Resolution {key, deps, computedAt = state.generation}
    recordDecision key =
      traceDecision (DecisionResolution key state.generation ((.computedAt) <$> Map.lookup key state.resolutions))
