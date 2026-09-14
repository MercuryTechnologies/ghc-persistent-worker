-- | Request expansion, task classification and result collection.
--
-- This module decides what to build and maps client requests to scheduler tasks.
-- It does not interact with GHC, the worker or the cache.
module GhcServer.Build.Classify where

import Control.Concurrent.MVar (modifyMVar_)
import Data.Either (partitionEithers)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Set (Set)
import qualified Data.Text as Text
import GHC (ModuleName)
import GhcServer.Build.Diff (UnitDiff (..), computeUnitDiff)
import GhcServer.Build.Schedule (
  BuildStatus,
  TaskKey (..),
  compileTasksFromSources,
  executeTasksFromSources,
  metadataTasks,
  )
import GhcServer.Data.BuildEnv (BuildEnv (..))
import GhcServer.Data.Request (
  EffectiveUnit (..),
  EffectiveUnits (..),
  effectiveUnitName,
  ScheduleRequest (..),
  UnitRequest (..),
  UnitScope (..),
  isCompileRequest,
  )
import GhcServer.Data.Unit (ClientModule, Project (..), Unit (..), clientModuleName, unitSources)
import GhcServer.Log (emitLog)
import System.OsPath (OsPath)
import System.OsPath.Extra (fromOsPath)
import Test.Data.Scheduler (Phase (..), Task (..))
import Types.Api (UnitName (..))

-- | Determine the effective request for each unit.
--
-- An empty 'ScheduleRequest' expands to 'UnitAll' for every unit.
-- Explicit requests keep their order, and the transitive dependencies are prepended.
--
-- Names with no matching unit are kept in 'EffectiveUnits.unknown'.
effectiveRequests :: Project -> ScheduleRequest -> EffectiveUnits
effectiveRequests project request
  | null request.steps =
    EffectiveUnits {
      resolved = [EffectiveUnit {unit, scope = Explicit UnitAll} | unit <- Map.elems project.units],
      unknown = []
    }
  | otherwise =
    EffectiveUnits {
      resolved = implicitEntries ++ explicitEntries,
      unknown = unknownNames
    }
  where
    (unknownNames, explicitEntries) =
      partitionEithers
        [ maybe (Left name) (\ unit -> Right EffectiveUnit {unit, scope = Explicit req}) (Map.lookup name project.units)
        | (name, req) <- request.steps
        ]

    requestMap = Map.fromList request.steps

    implicitEntries =
      [
        EffectiveUnit {unit, scope = ImplicitDep}
        | name <- Set.toAscList (transitiveDeps project (map fst request.steps))
        , not (Map.member name requestMap)
        , Just unit <- [Map.lookup name project.units]
      ]

-- | Classify a 'ScheduleRequest' into resolved metadata tasks and pending compile and execute tasks.
--
-- The sources of every effective unit are diffed against the previous build.
-- The diffs are stored in 'BuildEnv.diff', and they decide whether a unit's metadata step runs.
classifyBuildRequest ::
  BuildEnv ->
  ScheduleRequest ->
  IO ([Task TaskKey 'Resolved BuildStatus], [Task TaskKey 'Pending BuildStatus])
classifyBuildRequest env request = do
  diffs <- Map.fromList <$> traverse unitDiff reqs.resolved
  modifyMVar_ env.diff (pure . Map.union diffs)
  let
    runMeta name = maybe True (.runMeta) (Map.lookup name diffs)
    metaTasks = metadataTasks runMeta metaSpecs
  pure (metaTasks, pendingTasks)
  where
    reqs = effectiveRequests env.project request

    -- Unknown unit names still get a metadata task, which fails with a diagnostic.
    metaSpecs =
      [(eu.unit.name, eu.unit.depUnits) | eu <- reqs.resolved]
      ++ [(name, []) | name <- reqs.unknown]

    unitDiff eu = do
      d <- computeUnitDiff env.outputDir request.rebuild (forceAll eu.scope) eu.unit
      emitLog env.instrChan (eu.unit.name.text <> ":diff") "debug" $ Text.pack $
        "classify: runMeta=" ++ show d.runMeta
          ++ " forceAll=" ++ show d.forceAll
          ++ " changed=" ++ show (map fromOsPath (Set.toList d.changed))
          ++ " oldModules=" ++ show (Map.keys d.oldModules)
      pure (eu.unit.name, d)

    -- @--recompile@ makes the entire module sets of explicitly named units stale.
    forceAll = \case
      Explicit req -> request.recompile && isCompileRequest req
      ImplicitDep -> False

    -- @--recompile@ also enables the compile tasks of implicit dependency units.
    enableImplicitDeps = request.recompile

    pendingTasks = concatMap unitCompileTasks reqs.resolved ++ concatMap unitExecuteTasks reqs.resolved

    unitCompileTasks eu =
      compileTasksFromSources eu.unit.name (compileEnabledSources eu) (unitSources eu.unit)

    -- Whether a source file is enabled for compilation.
    --
    -- Requests for specific modules enable only the sources of those modules.
    -- Other explicit requests enable all sources or none.
    -- Implicit dependencies are controlled by @--recompile@.
    compileEnabledSources :: EffectiveUnit -> OsPath -> Bool
    compileEnabledSources eu = case eu.scope of
      Explicit (UnitModules mods) -> (`elem` selectedSources eu.unit mods)
      Explicit (UnitExecuteModules mods) -> (`elem` selectedSources eu.unit mods)
      Explicit req -> const (isCompileRequest req)
      ImplicitDep -> const enableImplicitDeps

    -- Only explicit execute requests produce execute tasks.
    unitExecuteTasks eu = case eu.scope of
      Explicit UnitExecute -> executeTasksFromSources eu.unit.name (unitSources eu.unit)
      Explicit (UnitExecuteModules mods) -> executeTasksFromSources eu.unit.name (selectedSources eu.unit mods)
      _ -> []

-- | The source files of the unit's modules whose names the client selected.
selectedSources :: Unit -> [ClientModule] -> [OsPath]
selectedSources unit mods =
  [src | (modName, src) <- unit.modules, elem modName selected]
  where
    selected = clientModuleName <$> mods

-- | The failures to record for a request that could not be classified: a metadata failure for every unit it
-- targets, so that the batch reports an error instead of silently building nothing.
requestFailures :: BuildEnv -> ScheduleRequest -> String -> [(TaskKey 'Resolved, String)]
requestFailures env request failure =
  [(MetaTask name, failure) | name <- names]
  where
    names = (effectiveUnitName <$> reqs.resolved) ++ reqs.unknown
    reqs = effectiveRequests env.project request

-- | Restrict the scheduler's failure set to the failures that belong to a set of units.
--
-- The scheduler keeps the failures of all earlier requests, so a result must not report units that the awaited
-- requests did not cover.
-- Failures of unit names that don't exist in the project are always kept, since requests for them leave no
-- other trace.
scopeFailures :: Project -> Set UnitName -> Map (TaskKey 'Resolved) String -> Map (TaskKey 'Resolved) String
scopeFailures project units =
  Map.filterWithKey \ key _ -> inScope (failureUnit key)
  where
    inScope name = Set.member name units || not (Map.member name project.units)

    failureUnit :: TaskKey 'Resolved -> UnitName
    failureUnit = \case
      MetaTask name -> name
      ResolvedModule name _ -> name
      ExecuteModule name _ -> name

-- | Collect a 'BuildResult' from the scheduler's failure set.
collectBuildResult :: Map (TaskKey 'Resolved) String -> BuildResult
collectBuildResult failures =
  BuildResult {
    success = null metaErrs && null compErrs,
    metadataErrors = metaErrs,
    compileErrors = compErrs
  }
  where
    metaErrs = [(name, msg) | (MetaTask name, msg) <- Map.toList failures]

    compErrs = [(name, modName, msg) | (ResolvedModule name modName, msg) <- Map.toList failures]

-- | Compute the transitive closure of unit dependencies from a set of root unit names.
transitiveDeps :: Project -> [UnitName] -> Set UnitName
transitiveDeps project =
  foldl' addDeps Set.empty
  where
    addDeps acc name
      | Set.member name acc = acc
      | otherwise = case Map.lookup name project.units of
        Nothing -> acc
        Just unit -> foldl' addDeps (Set.insert name acc) unit.depUnits

-- | A build result.
data BuildResult =
  BuildResult {
    success :: Bool,
    metadataErrors :: [(UnitName, String)],
    compileErrors :: [(UnitName, ModuleName, String)]
  }
  deriving stock (Show)
