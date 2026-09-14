module Test.Cache where

import qualified Data.Aeson as Aeson
import Data.Foldable (toList)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import GHC.Unit.Types (UnitId (..))
import Language.Haskell.Syntax.Module.Name (ModuleName (..))
import System.Directory.OsPath (createDirectoryIfMissing)
import qualified System.File.OsPath as OsPath
import System.OsPath.Extra (OsPath, fromOsPath, osp, (</>))
import Test.Build (metadataArgs)
import Test.Data.Env (SessionEnv (..))
import Test.Data.Project (
  BuildModule (..),
  Component (..),
  GenUnit (..),
  ModuleCache (..),
  ModuleKey (..),
  ResumeComponent (..),
  TaskKey (..),
  UnitCache (..),
  UnitKey,
  )
import Test.Data.Schedule (Schedule (..), ScheduleNode (..))
import Test.Path (
  cachedUnitPath,
  extDepModuleName,
  extDepName,
  moduleName,
  moduleSourcePath,
  unitCacheDir,
  unitName,
  )
import Types.Args (Args (..))
import Types.ByteString (toUtf8Lazy)
import Types.Imports (Import (..), ImportLevel (..), singleImport)
import Types.CachedDeps (
  CachedBuildPlan (..),
  CachedBuildPlans (..),
  CachedDep (..),
  CachedDeps (..),
  CachedModule (..),
  CachedUnit (..),
  JsonFs (..),
  jsonFsFromString,
  )

-- | Write the GHC arguments used to construct a unit state to a file, as it is done by Buck.
writeUnitArgs :: OsPath -> [String] -> UnitKey -> IO OsPath
writeUnitArgs tempDir ghcOptions unit = do
  createDirectoryIfMissing True dir
  let argsPath = dir </> [osp|unit_args|]
  OsPath.writeFile argsPath (toUtf8Lazy (unlines ghcOptions))
  pure argsPath
  where
    dir = tempDir </> unitCacheDir unit

cachedBuildPlan :: OsPath -> UnitKey -> CachedBuildPlan
cachedBuildPlan tempDir d =
  CachedBuildPlan {
    name = jsonFsFromString (unitName d),
    build_plan = tempDir </> unitCacheDir d </> [osp|cached_unit.json|]
  }

-- | Write the build plan index for a unit to a file.
-- These are consumed by both metadata and compile steps, and in the former we don't need to read them from files, so we
-- return them for direct use as well.
writeBuildPlans :: OsPath -> UnitKey -> [UnitKey] -> IO (OsPath, CachedBuildPlans)
writeBuildPlans tempDir unit depUnits = do
  Aeson.encodeFile (fromOsPath outFile) plans
  pure (outFile, plans)
  where
    outFile = tempDir </> unitCacheDir unit </> [osp|dep_units.json|]
    plans = CachedBuildPlans (cachedBuildPlan tempDir <$> depUnits)

-- | The full cache dataset describing a unit, used by compile steps to restore unit states in resume builds.
cachedUnit ::
  Map (JsonFs ModuleName) CachedModule ->
  OsPath ->
  OsPath ->
  CachedUnit
cachedUnit cache args depUnits =
  CachedUnit {
    build_plan = Nothing,
    is_binary = Just False, -- for now, only testing library
    unit_args = Just args,
    unit_buck_args = Nothing,
    dep_units = Just depUnits,
    cache = Just cache
  }

-- | One module entry for a unit's build plan cache file.
cachedModule :: SessionEnv -> BuildModule -> CachedModule
cachedModule env BuildModule {key, deps, extDeps} =
  CachedModule {
    source = env.sourceDir </> moduleSourcePath key,
    flags = [],
    -- The test project describes no import levels or boot imports. A test
    -- that needs them takes them from the worker's build plan.
    imports =
      foldMap (\ dep -> normal (unitName dep.unit) (moduleName dep)) (Set.toList deps)
      <> foldMap (\ i -> normal (extDepName i) (extDepModuleName i)) (toList extDeps)
  }
  where
    normal depUnit name =
      singleImport (jsonFsFromString depUnit)
        Import {name = jsonFsFromString name, level = NormalLevel, boot = False}

-- | One key-value pair for a module entry in a unit's build plan cache file.
buildPlanEntry ::
  SessionEnv ->
  BuildModule ->
  (JsonFs ModuleName, CachedModule)
buildPlanEntry env module_ =
  (jsonFsFromString (moduleName module_.key), cachedModule env module_)

-- | Write all unit-related cache files that need to be decoded at some point.
--
-- The full cached unit is only consumed by compile steps, so it is only written it here.
-- For metadata steps, the 'CachedBuildPlans' are decoded in "Types.BuckArgs", so we can pass it to the handler as data.
writeUnitCache ::
  SessionEnv ->
  [UnitKey] ->
  GenUnit BuildModule ->
  IO CachedBuildPlans
writeUnitCache env deps unit = do
  argsFile <- writeUnitArgs env.tempDir ((metadataArgs env unit).ghcOptions) unit.key
  (depUnitsFile, buildPlans) <- writeBuildPlans env.tempDir unit.key deps
  Aeson.encodeFile outFile (cachedUnit buildPlan argsFile depUnitsFile)
  pure buildPlans
  where
    buildPlan = Map.fromList (buildPlanEntry env <$> unit.modules)
    outFile = fromOsPath (env.tempDir </> cachedUnitPath unit.key)

-- | The transitive dependencies of a node (excluding the node itself) in dependency postorder, i.e. every node is
-- preceded by all of its own dependencies.
depClosurePostorder :: Ord k => Map k (Set k) -> k -> [k]
depClosurePostorder deps root =
  reverse (snd (foldl' visit ([root], []) (nodeDeps root)))
  where
    -- When @(seen', acc') = visit (seen, acc) k@:
    --
    -- Preconditions
    -- * @fromList acc `isSubsetOf` seen@
    --
    -- Postconditions
    -- * @member k seen'@
    -- * @descendentsOf k `isSubsetOf` seen'@
    -- * @seen `isSubsetOf` seen'@
    -- * @fromList acc' `isSubsetOf` seen'@
    -- * @descendantsOf k `isSubsetOf` dropWhile (/= k) acc'@
    visit (seen, acc) k
      | Set.member k seen = (seen, acc)
      | otherwise =
          let (seen', acc') = foldl' visit (Set.insert k seen, acc) (nodeDeps k)
          in (seen', k : acc')

    nodeDeps k = Map.findWithDefault Set.empty k deps

-- | Construct all module-related cache data.
--
-- Although compile steps do have to decode JSON files for the home unit build plan, that file is written in
-- 'writeUnitCache', since it's a single file used by each module.
-- So this only returns the path to that file, alongside the names of all dependency modules in 'CachedDeps', which
-- is decoded in "Types.BuckArgs", so we can pass it as data.
moduleCache ::
  SessionEnv ->
  Map TaskKey (Set TaskKey) ->
  ModuleKey ->
  (OsPath, CachedDeps)
moduleCache env taskDeps key =
  (unitPath, CachedDeps (mkCachedDep <$> depKeys))
  where
    mkCachedDep dc =
      CachedDep {
        name = jsonFsFromString (moduleName dc),
        package = jsonFsFromString (unitName dc.unit)
      }

    unitPath = env.tempDir </> cachedUnitPath key.unit

    depKeys = [m | TaskCompile m <- depClosurePostorder taskDeps (TaskCompile key)]

-- | Bundle a build task with its associated cache data for the resume build.
cacheTask ::
  SessionEnv ->
  -- | Dep graph of units.
  Map UnitKey (Set UnitKey) ->
  -- | Dep graph of tasks, consisting of units and modules.
  Map TaskKey (Set TaskKey) ->
  ScheduleNode TaskKey Component ->
  IO (ScheduleNode TaskKey ResumeComponent)
cacheTask env directDeps taskDeps task =
  case task.value of
    ComponentUnit unit -> do
      cachedBuildPlans <- Just <$> writeUnitCache env (depClosurePostorder directDeps unit.key) unit
      pure task {value = ResumeUnit unit (UnitCache {cachedBuildPlans})}
    ComponentModule moduleKey ->
      pure task {value = ResumeModule moduleKey (ModuleCache {cachedUnit = unitPath, cachedDeps})}
      where
        (unitPath, cachedDeps) = moduleCache env taskDeps moduleKey

-- | Transform a schedule for the resume build by constructing and writing all required cache data and JSON files and
-- bundling that data with the tasks.
writeResumeCache ::
  SessionEnv ->
  Schedule TaskKey Component ->
  IO (Schedule TaskKey ResumeComponent)
writeResumeCache env (Schedule tasks) =
  Schedule <$> traverse (cacheTask env directDeps taskDeps) tasks
  where
    taskDeps = Map.fromList [(task.key, task.deps) | task <- tasks]
    directDeps = Map.fromList [(unit.key, unit.depUnits) | ScheduleNode {value = ComponentUnit unit} <- tasks]
