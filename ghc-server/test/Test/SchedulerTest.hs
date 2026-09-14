-- | Unit tests for 'Test.Scheduler' pure functions.
module Test.SchedulerTest where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import Hedgehog (TestT, property, test, withTests, (===))
import Test.Data.Scheduler (Generation, Phase (..), Resolution (..), SchedulerState (..), Task (..), TaskResult (..))
import Test.Scheduler.Active (classifyTaskIn)
import Test.Scheduler.Decision (Traced, evalTraced)
import Test.Scheduler.Pending (addResolutions, insertPending, promote, promoteEnabled)
import Test.Scheduler.State (bumpGeneration, recordResult)
import Test.Tasty (DependencyType (..), TestName, TestTree, dependentTestGroup)
import Test.Tasty.Hedgehog (testProperty)

-- ---------------------------------------------------------------------------
-- Test key and task types using Int-based keys
-- ---------------------------------------------------------------------------

-- | Phase-indexed key for testing, with the same underlying type for both phases.
data TestKey (p :: Phase) where
  TK :: Int -> TestKey p

deriving stock instance Show (TestKey p)
deriving stock instance Eq (TestKey p)
deriving stock instance Ord (TestKey p)

-- | Simple task value type for testing.
data TestTask =
  PendingVal Int
  |
  ResolvedVal Int
  deriving stock (Show, Eq)

type Key = Int
type State = SchedulerState TestKey TestTask String ()

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

unitTest :: TestName -> TestT IO () -> TestTree
unitTest desc t =
  testProperty desc (withTests 1 (property (test t)))

-- | The generation of a scheduler that has not processed any request.
initialGeneration :: Generation
initialGeneration = 0

nextGeneration :: Generation -> Generation
nextGeneration = succ

-- | The generation the pure tests operate in.
--
-- It is newer than 'initialGeneration', so resolutions stamped with it are newer than earlier completions.
testGeneration :: Generation
testGeneration = nextGeneration initialGeneration

-- | Activate a task that is not part of a batch.
classifyTask :: Task TestKey 'Resolved TestTask -> State -> Traced TestKey State
classifyTask =
  classifyTaskIn Set.empty

emptyState :: State
emptyState =
  SchedulerState {
    unsatisfied = Map.empty,
    ready = [],
    pending = Map.empty,
    completed = Map.empty,
    accepted = Map.empty,
    activeCount = 0,
    failures = Map.empty,
    resolutions = Map.empty,
    generation = testGeneration,
    ext = ()
  }

pendingTask :: Key -> Set Key -> Bool -> Int -> Task TestKey 'Pending TestTask
pendingTask k deps isEnabled val =
  Task {key = TK k, deps = Set.map TK deps, enabled = isEnabled, value = PendingVal val}

pendingKeys :: State -> Set Key
pendingKeys = Set.map (\(TK k) -> k) . Map.keysSet . (.pending)

unsatisfiedKeys :: State -> Set Key
unsatisfiedKeys = Set.map (\(TK k) -> k) . Map.keysSet . (.unsatisfied)

readyKeys :: State -> Set Key
readyKeys = Set.fromList . map (\(TK k) -> k) . map (.key) . (.ready)

-- | Build a resolution map from keys and pending deps, stamped with 'testGeneration'.
--
-- The task value of each entry is ignored.
mkResolutions :: [(Key, (TestTask, Set Key))] -> Map.Map (TestKey 'Pending) (Resolution TestKey)
mkResolutions =
  Map.fromList . map \(k, (_v, deps)) ->
    (TK k, Resolution {key = TK k, deps = Set.map TK deps, computedAt = testGeneration})

-- | Raw resolution input in the shape that 'addResolutions' accepts.
rawResolutions ::
  [(Key, (TestTask, Set Key))] ->
  Map.Map (TestKey 'Pending) (TestKey 'Resolved, Set (TestKey 'Pending))
rawResolutions =
  Map.fromList . map \(k, (_v, deps)) -> (TK k, (TK k, Set.map TK deps))


-- ---------------------------------------------------------------------------
-- Promote test spec
-- ---------------------------------------------------------------------------

-- | Specification for a @promote@ or @promoteEnabled@ test.
data PromoteSpec =
  PromoteSpec {
    pending_ :: [(Key, Set Key, Bool, Int)]
    ,
    completed_ :: Set Key
    ,
    accepted_ :: Set Key
    ,
    resolutions_ :: [(Key, (TestTask, Set Key))]
    ,
    -- | Keys to promote (used only by @promote@, ignored by @promoteEnabled@).
    promoteKeys :: Set Key
    ,
    expectPending :: Set Key
    ,
    expectUnsatisfied :: Set Key
    ,
    expectReady :: Set Key
  }

defaultPromoteSpec :: PromoteSpec
defaultPromoteSpec =
  PromoteSpec {
    pending_ = [],
    completed_ = Set.empty,
    accepted_ = Set.empty,
    resolutions_ = [],
    promoteKeys = Set.empty,
    expectPending = Set.empty,
    expectUnsatisfied = Set.empty,
    expectReady = Set.empty
  }

specState :: PromoteSpec -> State
specState spec =
  emptyState {
    pending = Map.fromList [(TK k, pendingTask k deps en val) | (k, deps, en, val) <- spec.pending_],
    completed = Map.fromSet (const initialGeneration) (Set.map TK spec.completed_),
    accepted = Map.fromSet (const testGeneration) (Set.map TK spec.accepted_),
    resolutions = mkResolutions spec.resolutions_
  }

runPromote :: PromoteSpec -> TestT IO ()
runPromote spec = do
  let result = evalTraced (promote (Set.map TK spec.promoteKeys) (specState spec))
  spec.expectPending === pendingKeys result
  spec.expectUnsatisfied === unsatisfiedKeys result
  spec.expectReady === readyKeys result

runPromoteEnabled :: PromoteSpec -> TestT IO ()
runPromoteEnabled spec = do
  let result = evalTraced (promoteEnabled (specState spec))
  spec.expectPending === pendingKeys result
  spec.expectUnsatisfied === unsatisfiedKeys result
  spec.expectReady === readyKeys result

-- ---------------------------------------------------------------------------
-- Tests for 'promote'
-- ---------------------------------------------------------------------------

test_promoteSingleNoDeps :: TestTree
test_promoteSingleNoDeps =
  unitTest "single task with no deps becomes ready" do
    runPromote defaultPromoteSpec {
      pending_ = [(1, Set.empty, False, 10)],
      resolutions_ = [(1, (ResolvedVal 10, Set.empty))],
      promoteKeys = Set.singleton 1,
      expectReady = Set.singleton 1
    }

test_promoteWithUnmetDep :: TestTree
test_promoteWithUnmetDep =
  unitTest "task with unmet dep goes to unsatisfied" do
    runPromote defaultPromoteSpec {
      pending_ = [(1, Set.singleton 99, False, 10)],
      resolutions_ = [(1, (ResolvedVal 10, Set.empty))],
      promoteKeys = Set.singleton 1,
      expectUnsatisfied = Set.singleton 1
    }

test_promoteDepAlreadyCompleted :: TestTree
test_promoteDepAlreadyCompleted =
  unitTest "task whose dep is completed becomes ready" do
    runPromote defaultPromoteSpec {
      pending_ = [(1, Set.singleton 2, False, 10)],
      completed_ = Set.singleton 2,
      resolutions_ = [(1, (ResolvedVal 10, Set.empty))],
      promoteKeys = Set.singleton 1,
      expectReady = Set.singleton 1
    }

test_promoteExtraDeps :: TestTree
test_promoteExtraDeps =
  unitTest "extra deps from resolution map are added" do
    -- Task 1 has an existing dep on resolved key 99 (from task.deps)
    -- and an extra pending dep on key 2 (from the resolution map).
    -- Both deps contribute to the unsatisfied set.
    runPromote defaultPromoteSpec {
      pending_ = [(1, Set.singleton 99, False, 10), (2, Set.empty, False, 20)],
      resolutions_ =
        [ (1, (ResolvedVal 10, Set.singleton 2))
        , (2, (ResolvedVal 20, Set.empty))
        ],
      promoteKeys = Set.singleton 1,
      expectUnsatisfied = Set.singleton 1,
      expectReady = Set.singleton 2
    }

test_promoteTransitive :: TestTree
test_promoteTransitive =
  unitTest "transitive promotion through pending deps" do
    runPromote defaultPromoteSpec {
      pending_ =
        [ (1, Set.empty, False, 10)
        , (2, Set.empty, False, 20)
        ],
      resolutions_ =
        [ (1, (ResolvedVal 10, Set.singleton 2))
        , (2, (ResolvedVal 20, Set.empty))
        ],
      promoteKeys = Set.singleton 1,
      expectReady = Set.singleton 2,
      expectUnsatisfied = Set.singleton 1
    }

test_promoteNotInPending :: TestTree
test_promoteNotInPending =
  unitTest "promoting key not in pending is a no-op" do
    runPromote defaultPromoteSpec {
      pending_ = [(1, Set.empty, False, 10)],
      resolutions_ = [(99, (ResolvedVal 99, Set.empty))],
      promoteKeys = Set.singleton 99,
      expectPending = Set.singleton 1
    }

test_promoteNoResolution :: TestTree
test_promoteNoResolution =
  unitTest "pending task without resolution stays pending" do
    runPromote defaultPromoteSpec {
      pending_ = [(1, Set.empty, False, 10)],
      promoteKeys = Set.singleton 1,
      expectPending = Set.singleton 1
    }

test_promoteAlreadyAccepted :: TestTree
test_promoteAlreadyAccepted =
  unitTest "already-accepted key is not in pending, skipped" do
    runPromote defaultPromoteSpec {
      accepted_ = Set.singleton 1,
      resolutions_ = [(1, (ResolvedVal 10, Set.empty))],
      promoteKeys = Set.singleton 1
    }

test_promoteUpdatesAccepted :: TestTree
test_promoteUpdatesAccepted =
  unitTest "promoted tasks are added to accepted set" do
    let
      spec = defaultPromoteSpec {
        pending_ = [(1, Set.empty, False, 10)],
        resolutions_ = [(1, (ResolvedVal 10, Set.empty))],
        promoteKeys = Set.singleton 1
      }
      result = evalTraced (promote (Set.map TK spec.promoteKeys) (specState spec))
    Set.member (TK 1) (Map.keysSet result.accepted) === True

-- ---------------------------------------------------------------------------
-- Tests for 'promoteEnabled'
-- ---------------------------------------------------------------------------

test_promoteEnabledSkipsDisabled :: TestTree
test_promoteEnabledSkipsDisabled =
  unitTest "promoteEnabled skips disabled tasks" do
    runPromoteEnabled defaultPromoteSpec {
      pending_ =
        [ (1, Set.empty, True, 10)
        , (2, Set.empty, False, 20)
        ],
      resolutions_ =
        [ (1, (ResolvedVal 10, Set.empty))
        , (2, (ResolvedVal 20, Set.empty))
        ],
      expectReady = Set.singleton 1,
      expectPending = Set.singleton 2
    }

test_promoteEnabledNoResolution :: TestTree
test_promoteEnabledNoResolution =
  unitTest "promoteEnabled skips enabled tasks without resolution" do
    runPromoteEnabled defaultPromoteSpec {
      pending_ =
        [ (1, Set.empty, True, 10)
        , (2, Set.empty, True, 20)
        ],
      resolutions_ = [(1, (ResolvedVal 10, Set.empty))],
      expectReady = Set.singleton 1,
      expectPending = Set.singleton 2
    }

test_promoteEnabledTransitive :: TestTree
test_promoteEnabledTransitive =
  unitTest "promoteEnabled transitively promotes disabled deps" do
    runPromoteEnabled defaultPromoteSpec {
      pending_ =
        [ (1, Set.empty, True, 10)
        , (2, Set.empty, False, 20)
        ],
      resolutions_ =
        [ (1, (ResolvedVal 10, Set.singleton 2))
        , (2, (ResolvedVal 20, Set.empty))
        ],
      expectReady = Set.singleton 2,
      expectUnsatisfied = Set.singleton 1
    }

-- ---------------------------------------------------------------------------
-- Tests for 'insertPending'
-- ---------------------------------------------------------------------------

test_insertPendingMergesEnabled :: TestTree
test_insertPendingMergesEnabled =
  unitTest "insertPending merges enabled with OR" do
    let
      state = emptyState {
        pending = Map.singleton (TK 1) (pendingTask 1 Set.empty False 10)
      }
      result = evalTraced (insertPending (pendingTask 1 Set.empty True 10) state)
    case Map.lookup (TK 1) result.pending of
      Just t -> t.enabled === True
      Nothing -> fail "task should be in pending"

test_insertPendingResolvesImmediately :: TestTree
test_insertPendingResolvesImmediately =
  unitTest "insertPending resolves immediately when resolution exists and enabled" do
    let
      state = emptyState {
        resolutions = mkResolutions [(1, (ResolvedVal 10, Set.empty))]
      }
      result = evalTraced (insertPending (pendingTask 1 Set.empty True 10) state)
    Map.null result.pending === True
    readyKeys result === Set.singleton 1

-- | Two requests that submit a pending task for the same key with a cached resolution
-- must not append a duplicate entry to the ready list.
test_insertPendingDoesNotDuplicateAlreadyAcceptedReadyTask :: TestTree
test_insertPendingDoesNotDuplicateAlreadyAcceptedReadyTask =
  unitTest "insertPending does not duplicate an already-accepted ready task" do
    let
      state = emptyState {
        resolutions = mkResolutions [(1, (ResolvedVal 10, Set.empty))]
      }
      afterFirst = evalTraced (insertPending (pendingTask 1 Set.empty True 10) state)
      afterSecond = evalTraced (insertPending (pendingTask 1 Set.empty True 10) afterFirst)
    length afterFirst.ready === 1
    Map.null afterSecond.pending === True
    length afterSecond.ready === 1

-- ---------------------------------------------------------------------------
-- Tests for 'addResolutions'
-- ---------------------------------------------------------------------------

test_addResolutionsPromotesPending :: TestTree
test_addResolutionsPromotesPending =
  unitTest "addResolutions promotes enabled pending tasks" do
    let
      state = emptyState {
        pending = Map.fromList
          [ (TK 1, pendingTask 1 Set.empty True 10)
          , (TK 2, pendingTask 2 Set.empty False 20)
          ]
      }
      result = evalTraced (addResolutions (rawResolutions [(1, (ResolvedVal 10, Set.empty)), (2, (ResolvedVal 20, Set.empty))]) state)
    pendingKeys result === Set.singleton 2
    readyKeys result === Set.singleton 1

-- ---------------------------------------------------------------------------
-- Tests for recordResult
-- ---------------------------------------------------------------------------

test_recordResultRemovesFromAccepted :: TestTree
test_recordResultRemovesFromAccepted =
  unitTest "recordResult removes the completed key from accepted" do
    let
      state = emptyState {accepted = Map.singleton (TK 1) testGeneration}
      result = evalTraced (recordResult (TK 1) (TaskSuccess Nothing) state)
    Map.member (TK 1) result.accepted === False
    Map.member (TK 1) result.completed === True

-- | A key can be classified again after it completed.
test_classifyTaskCanReactivateAfterCompletion :: TestTree
test_classifyTaskCanReactivateAfterCompletion =
  unitTest "classifyTask can re-activate a key after its earlier completion" do
    let
      task = Task {key = TK 1, deps = Set.empty, enabled = True, value = ResolvedVal 10}
      afterFirst = evalTraced (classifyTask task emptyState)
      -- The ready task is dispatched, so only 'accepted' can account for the key reappearing.
      dispatched = afterFirst {ready = []}
      afterCompletion = evalTraced (recordResult (TK 1) (TaskSuccess Nothing) dispatched)
      afterSecond = evalTraced (classifyTask task afterCompletion)
    readyKeys afterFirst === Set.singleton 1
    readyKeys afterSecond === Set.singleton 1

-- | A shared dependency of many sibling requests is promoted to ready exactly once.
--
-- The siblings are submitted sequentially, while the dependency's own task has not finished.
test_sharedDependencyResolvedOnceAcrossManySiblings :: TestTree
test_sharedDependencyResolvedOnceAcrossManySiblings =
  unitTest "a shared dependency is resolved once across many sibling requests" do
    let
      siblingCount = 30
      siblings = [1 .. siblingCount]
      resolutions =
        mkResolutions ((0, (ResolvedVal 0, Set.empty)) : [(i, (ResolvedVal i, Set.singleton 0)) | i <- siblings])
      initial =
        emptyState {
          pending = Map.fromList ((TK 0, pendingTask 0 Set.empty False 0) : [(TK i, pendingTask i Set.empty True i) | i <- siblings]),
          resolutions
        }
      submitSibling state i = evalTraced (insertPending (pendingTask i Set.empty True i) state)
      final = foldl' submitSibling initial siblings
      sharedDepReadyCount = length (filter (\t -> t.key == TK 0) final.ready)
    sharedDepReadyCount === 1
    Map.null final.pending === True

-- ---------------------------------------------------------------------------
-- Tests for generation-based eligibility
-- ---------------------------------------------------------------------------

-- | A resolution that is not newer than the key's completion does not activate the task.
--
-- The task stays pending, so that a later generation can still activate it.
test_upToDateResolutionDoesNotReactivate :: TestTree
test_upToDateResolutionDoesNotReactivate =
  unitTest "a resolution no newer than the key's completion does not re-activate it" do
    let
      state = emptyState {
        completed = Map.singleton (TK 1) testGeneration,
        resolutions = mkResolutions [(1, (ResolvedVal 10, Set.empty))]
      }
      result = evalTraced (insertPending (pendingTask 1 Set.empty True 10) state)
    readyKeys result === Set.empty
    unsatisfiedKeys result === Set.empty
    pendingKeys result === Set.singleton 1

-- | A resolution from a newer generation activates a completed key again.
test_staleResolutionReactivatesCompletedKey :: TestTree
test_staleResolutionReactivatesCompletedKey =
  unitTest "a resolution newer than the key's completion re-activates it" do
    let
      state = emptyState {
        completed = Map.singleton (TK 1) testGeneration,
        generation = nextGeneration testGeneration,
        pending = Map.singleton (TK 1) (pendingTask 1 Set.empty True 10)
      }
      result = evalTraced (addResolutions (rawResolutions [(1, (ResolvedVal 10, Set.empty))]) state)
    readyKeys result === Set.singleton 1
    pendingKeys result === Set.empty

-- | A key that is currently being built is never dispatched twice, regardless of the resolution's generation.
-- The pending entry is consumed, since the requested work is already happening.
test_inFlightKeyIsDedupedRegardlessOfGeneration :: TestTree
test_inFlightKeyIsDedupedRegardlessOfGeneration =
  unitTest "an in-flight key is deduped even for a newer resolution" do
    let
      state = emptyState {
        accepted = Map.singleton (TK 1) initialGeneration,
        resolutions = mkResolutions [(1, (ResolvedVal 10, Set.empty))]
      }
      result = evalTraced (insertPending (pendingTask 1 Set.empty True 10) state)
    readyKeys result === Set.empty
    unsatisfiedKeys result === Set.empty
    pendingKeys result === Set.empty

-- | Completions are stamped with the generation the task was activated in, not the one current when it finished.
-- A request that arrived while the task was running did not influence it.
test_completionUsesActivationGeneration :: TestTree
test_completionUsesActivationGeneration =
  unitTest "a completion is stamped with the generation it was activated in" do
    let
      activated = evalTraced (classifyTask (Task {key = TK 1, deps = Set.empty, enabled = True, value = ResolvedVal 10}) emptyState)
      -- A further request arrives while the task is in flight.
      later = (evalTraced (bumpGeneration activated)) {ready = []}
      result = evalTraced (recordResult (TK 1) (TaskSuccess Nothing) later)
    Map.lookup (TK 1) result.completed === Just testGeneration

-- ---------------------------------------------------------------------------
-- Test tree
-- ---------------------------------------------------------------------------

test_scheduler :: TestTree
test_scheduler =
  dependentTestGroup "Test.Scheduler" AllFinish
    [ dependentTestGroup "promote" AllFinish
        [ test_promoteSingleNoDeps
        , test_promoteWithUnmetDep
        , test_promoteDepAlreadyCompleted
        , test_promoteExtraDeps
        , test_promoteTransitive
        , test_promoteNotInPending
        , test_promoteNoResolution
        , test_promoteAlreadyAccepted
        , test_promoteUpdatesAccepted
        ]
    , dependentTestGroup "promoteEnabled" AllFinish
        [ test_promoteEnabledSkipsDisabled
        , test_promoteEnabledNoResolution
        , test_promoteEnabledTransitive
        ]
    , dependentTestGroup "addResolutions" AllFinish
        [ test_addResolutionsPromotesPending
        ]
    , dependentTestGroup "insertPending" AllFinish
    [ test_insertPendingMergesEnabled
        , test_insertPendingResolvesImmediately
        , test_insertPendingDoesNotDuplicateAlreadyAcceptedReadyTask
        ]
    , dependentTestGroup "recordResult" AllFinish
        [ test_recordResultRemovesFromAccepted
        , test_classifyTaskCanReactivateAfterCompletion
        , test_sharedDependencyResolvedOnceAcrossManySiblings
        ]
    , dependentTestGroup "generations" AllFinish
        [ test_upToDateResolutionDoesNotReactivate
        , test_staleResolutionReactivatesCompletedKey
        , test_inFlightKeyIsDedupedRegardlessOfGeneration
        , test_completionUsesActivationGeneration
        ]
    ]
