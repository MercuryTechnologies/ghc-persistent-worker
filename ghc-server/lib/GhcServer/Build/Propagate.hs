-- | Bridge between the scheduler and GHC: task dispatch, metadata propagation, and resolution.
--
-- When a metadata task completes, the scheduler needs to know which compile tasks to activate
-- and what their module-level dependencies are.  This module computes that resolution data
-- from the unit's @cached_unit.json@ (written by 'runMetadata' for fresh units, or present from
-- a prior build for cached units) and promotes the newly eligible compile tasks.
--
-- The separation from 'GhcServer.Build.Classify' (request expansion) and 'GhcServer.Build'
-- (lifecycle management) keeps each module focused on one concern.
module GhcServer.Build.Propagate where

import Control.Concurrent.MVar (readMVar)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Data.IORef (atomicModifyIORef')
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Text (Text)
import GHC (ModuleName)
import qualified GHC.Utils.Outputable as O
import GHC.Utils.Outputable (ppr, (<+>))
import GhcServer.Build.Compile (compileSingleModule)
import GhcServer.Build.Diff (UnitDiff (..), changedModuleKeys, moduleGraphDelta, staleClosure)
import GhcServer.Build.Execute (executeModuleTask)
import GhcServer.Build.Metadata (runMetadata)
import GhcServer.Build.Schedule (
  BuildExt (..),
  BuildStatus (..),
  ModuleInfo (..),
  ModuleKey (..),
  TaskKey (..),
  buildModuleCachedDeps,
  resolutionsFromModuleMap,
  resolveFromCachedUnit,
  taskUnit,
  )
import GhcServer.Data.BuildCache (BuildCache (..))
import GhcServer.Data.BuildEnv (BuildEnv (..))
import GhcServer.Data.Unit (Project (..), Unit (..))
import GhcServer.Data.BuildEvent (BuildEvent (..), logEvent)
import GhcServer.Log qualified as Log
import GhcServer.Log (emitLog)
import Test.Data.Scheduler (Phase (..), Propagated (..), SchedulerState (..), Task (..), TaskResult (..))
import Types.Api (
  Event (..),
  HomeModule (..),
  MemoryUsage,
  RequestId (..),
  Target (..),
  UnitName (..),
  fromGhcModuleName,
  )
import Types.Log (Logger (..))


-- | Convert a list of error messages to a 'TaskResult'.
taskResultFromErrors :: [(a, String)] -> TaskResult String
taskResultFromErrors = \case
  [] -> TaskSuccess Nothing
  (_, msg) : _ -> TaskFailed msg

-- | Push an instrumentation event to the UI's channel, if instrumentation is enabled.
emitEvent :: BuildEnv -> Event -> IO ()
emitEvent env = Log.emitEvent env.instrChan

-- | Allocate a fresh, server-lifetime-unique request id for a task-dispatch instance (see 'dispatchTask'),
-- included in the 'CompileStart'\/'CompileEnd'\/'PhaseStart'\/'PhaseEnd' events that instance emits, so the
-- @instrument@ UI can match events to the exact task instance instead of matching by target text (which
-- collides when the same target is dispatched more than once, e.g. as both a direct request and a transitive
-- dependency of another request).
nextRequestId :: BuildEnv -> IO RequestId
nextRequestId env = RequestId <$> atomicModifyIORef' env.requestIdCounter \ n -> (n + 1, n)

-- | Send a 'CompileStart' event for a metadata or compile task about to run.
emitTaskStart :: BuildEnv -> RequestId -> Target -> IO ()
emitTaskStart env requestId target = emitEvent env CompileStart {target, debuggable = False, process = False, requestId}

-- | Send a 'CompileEnd' event for a metadata or compile task that just finished, deriving the exit code,
-- stderr content, and any exfiltrated result payload from the task's 'TaskResult' (see
-- 'GhcServer.Build.Execute.executeModuleTask' for the only task kind that ever produces a payload). @stats@
-- carries the RTS memory stats a subprocess execute task's child reported, 'Nothing' for every other task kind.
-- @noMain@ is 'True' only for an execute task whose module has no @main@ (see 'dispatchTask''s 'ExecuteModule'
-- case), 'False' for every other call site.
emitTaskEnd :: BuildEnv -> RequestId -> Target -> TaskResult String -> Maybe MemoryUsage -> Bool -> IO ()
emitTaskEnd env requestId target result stats noMain = do
  emitEvent env CompileEnd {
    target,
    exitCode = case result of
      TaskSuccess _ -> 0
      TaskFailed _ -> 1,
    stderr = case result of
      TaskSuccess _ -> ""
      TaskFailed msg -> msg,
    result = case result of
      TaskSuccess mResultStr -> Text.unpack <$> mResultStr
      TaskFailed _ -> Nothing,
    maxMemory = stats,
    noMain,
    requestId
  }

-- | Run an instrumented task: emits 'CompileStart' before and 'CompileEnd' after, deriving the target's
-- display text from the given unit\/module description.
withTaskEvents :: BuildEnv -> RequestId -> Target -> IO (TaskResult String) -> IO (TaskResult String)
withTaskEvents env requestId target action = do
  emitTaskStart env requestId target
  result <- action
  emitTaskEnd env requestId target result Nothing False
  pure result

-- | Skip metadata for a unit whose Phase 0 analysis found no changes.
skipMetadata :: BuildEnv -> UnitName -> IO (TaskResult String)
skipMetadata env name = do
  env.log.debug ("Skipping metadata (unchanged): " <> name.text)
  logEvent env.events (MetadataSkipped name)
  pure (TaskSuccess Nothing)

-- | Compile a single module.
--
-- Before compilation, assembles 'CachedDeps' from the 'BuildExt' module map
-- and passes them to the worker for HPT pre-population.
compile :: BuildExt -> BuildEnv -> Unit -> ModuleName -> RequestId -> IO (TaskResult String)
compile ext env unit modName requestId = do
  env.log.debugD ("Compile:" <+> O.text (Text.unpack unit.name.text) O.<> ":" O.<> ppr modName)
  logEvent env.events (ModuleCompiled unit.name modName)
  (result, _) <- compileSingleModule env unit modName cachedDeps requestId
  pure (taskResultFromErrors [(errUnit, errors) | (errUnit, _, errors) <- result])
  where
    cachedDeps = buildModuleCachedDeps ext.moduleMap ModuleKey {unit = unit.name, name = modName}

-- | Dispatch a resolved build task to the appropriate GHC operation.
--
-- Dispatch is blind: all decisions (whether metadata must run, which modules are stale) were made
-- during classification (Phase 0) and metadata propagation (Phase 2).  A compile task only exists
-- for stale modules, so it always compiles.
--
-- The task's unit is resolved once here, so that the individual operations receive a 'Unit' rather
-- than repeating the lookup.  Unit names that reach the scheduler without a matching project entry
-- (they can be typed by the UI) fail their task with a diagnostic naming the unit.
dispatchTask :: BuildEnv -> BuildExt -> Task TaskKey 'Resolved BuildStatus -> IO (TaskResult String)
dispatchTask env ext task =
  case Map.lookup unitName env.project.units of
    Nothing -> pure (TaskFailed ("Unit not found in project: " ++ Text.unpack unitName.text))
    Just unit -> dispatch unit
  where
    unitName = taskUnit task.key

    dispatch unit = case task.key of
      MetaTask name
        | task.value.runMeta -> do
          requestId <- nextRequestId env
          withTaskEvents env requestId TargetUnit {name} (taskResultFromErrors . fst <$> runMetadata env unit)
        | otherwise -> skipMetadata env name
      ResolvedModule _ name -> do
        requestId <- nextRequestId env
        withTaskEvents env requestId (moduleEventTarget name) (compile ext env unit name requestId)
      ExecuteModule _ name -> do
        requestId <- nextRequestId env
        let target = moduleEventTarget name
        emitTaskStart env requestId target
        executeModuleTask env ext unit name requestId >>= \case
          -- The module has no 'main': the task still completes successfully, but the end event is
          -- tagged 'noMain' so the UI can drop the row.
          Nothing -> do
            emitTaskEnd env requestId target (TaskSuccess Nothing) Nothing True
            pure (TaskSuccess Nothing)
          Just result -> do
            emitTaskEnd env requestId target result Nothing False
            pure result

    moduleEventTarget name = TargetModule {key = HomeModule {unit = unitName, name = fromGhcModuleName name}}

-- | Compute the resolution map for a unit's compile tasks.
--
-- Loads @cached_unit.json@ from disk and reconstructs the resolution map from its module data. Called only
-- after a metadata task succeeds, and 'runMetadata' always writes @cached_unit.json@ on success -- so a missing
-- file here indicates the metadata step and the cache are out of sync, and is treated as a task failure rather
-- than silently resolving to no modules.
computeResolutions ::
  BuildCache ->
  BuildEnv ->
  UnitName ->
  SchedulerState TaskKey BuildStatus String BuildExt ->
  ExceptT Text IO (Map ModuleKey ModuleInfo)
computeResolutions cache env name _state =
  cache.loadUnit name >>= \case
    Nothing -> throwE ("computeResolutions: missing cached_unit.json for " <> name.text <> " after successful metadata")
    Just cu -> do
      liftIO $ logEvent env.events (ResolutionComputed name)
      pure (resolveFromCachedUnit name env.outputDir cu)

-- | Propagate a task's completion to the scheduler state.
--
-- On successful metadata completion, runs the Phase 2 analysis: seeds the staleness set with
-- the unit's changed modules (Phase 0), the module-graph delta against the pre-refresh graph,
-- and (for @--recompile@) the unit's entire module set; extends the current generation's stale
-- closure by downstream reachability over the merged module graph; and derives resolutions
-- restricted to stale modules.  If the unit's cache cannot be decoded, the completion is turned into a
-- 'TaskFailed'.  For all other completions the result and extension state are returned unchanged, with no
-- resolutions.
propagateCompletion ::
  BuildCache ->
  BuildEnv ->
  TaskKey 'Resolved ->
  TaskResult String ->
  SchedulerState TaskKey BuildStatus String BuildExt ->
  IO (Propagated TaskKey String BuildExt)
propagateCompletion cache env (MetaTask name) (TaskSuccess payload) state =
  runExceptT (computeResolutions cache env name state) >>= \case
    Left err -> do
      let errS = Text.unpack err
      env.log.debug ("Cache decode failure during propagation: " <> err)
      pure Propagated {result = TaskFailed errS, newExt = state.ext, newResolutions = Map.empty}
    Right newModules -> do
      diffs <- readMVar env.diff
      let
        unitDiff = Map.lookup name diffs
        seeds = case unitDiff of
          Nothing -> Map.keysSet newModules
          Just d ->
            changedModuleKeys d.changed newModules
            <> moduleGraphDelta d.oldModules newModules
            <> (if d.forceAll then Map.keysSet newModules else Set.empty)
        merged = Map.union newModules state.ext.moduleMap
        -- Staleness accumulates within a generation (so a later unit's closure can follow
        -- edges into an earlier unit's stale modules) but must not survive across
        -- generations: each request re-derives its own staleness from the digest records on
        -- disk, and inheriting the previous request's set would re-schedule work that has
        -- already been done.
        priorStale
          | state.ext.staleGen == state.generation = state.ext.stale
          | otherwise = Set.empty
        stale = staleClosure (seeds <> priorStale) merged
        newResolutions = resolutionsFromModuleMap stale state.ext.moduleMap newModules
        ext' = BuildExt {moduleMap = merged, stale, staleGen = state.generation}
      emitLog env.instrChan (name.text <> ":propagate") "debug" $ Text.pack $
        "gen=" ++ show state.generation
          ++ " seeds=" ++ show (Set.toList seeds)
          ++ " priorStale=" ++ show (Set.toList priorStale)
          ++ " stale=" ++ show (Set.toList stale)
          ++ " newResolutions=" ++ show (Map.keys newResolutions)
      pure Propagated {result = TaskSuccess payload, newExt = ext', newResolutions}
propagateCompletion _ _ _ result state =
  pure Propagated {result, newExt = state.ext, newResolutions = Map.empty}
