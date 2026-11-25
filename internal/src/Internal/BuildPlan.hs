{-# LANGUAGE CPP, PatternSynonyms, FieldSelectors #-}

module Internal.BuildPlan where

import Control.Monad (unless)
import Data.Either (partitionEithers)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..), groupAllWith)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Traversable (for)
import qualified GHC
import GHC (Target)
import GHC.Data.Maybe (mapMaybe)
import GHC.Driver.Backend (noBackend)
import GHC.Driver.DynFlags (backend)
import GHC.Driver.Env (HscEnv (..), hscActiveUnitId, hsc_units)
import GHC.Driver.Errors.Types (DriverMessages, GhcMessage (..))
import GHC.Driver.Monad (GhcMonad (..), liftIO, withSession)
import GHC.Driver.Phases (Phase (Unlit), StopPhase (..), startPhase)
import GHC.Driver.Pipeline (TPhase (..), mkPipeEnv, runPipeline, use)
import GHC.Driver.Pipeline.Monad (PipelineOutput (..))
import GHC.Driver.Session (pgm_F)
import GHC.Types.Error (unionManyMessages)
import GHC.Types.SourceError (throwErrors)
import GHC.Types.Unique.Map (UniqMap)
import GHC.Unit (GenWithIsBoot (..), UnitState (..))
import GHC.Unit.Env (UnitEnv (..))
import GHC.Unit.Home.Graph (unitEnv_keys)
import GHC.Unit.Module (IsBootInterface (..), ModLocation (..), ModuleName (..), UnitId (..))
import GHC.Unit.Module.Graph (
  ModNodeKeyWithUid (..),
  ModuleGraph,
  ModuleGraphNode (..),
  NodeKey (..),
  mgModSummaries',
  msKey,
  )
import GHC.Unit.Module.ModSummary (ModSummary (..), isBootSummary, msHsFilePath, ms_mod_name, ms_unitid)
import GHC.Utils.Error (isEmptyMessages)
import GHC.Utils.Misc (ordNub)
import Internal.BuildPlan.External (packageName, unitImports)
import Internal.BuildPlan.Json (assembleFields, mergePackageDeps)
import qualified Internal.Compat.FixedNodes as FixedNodes
import Internal.Compat.FixedNodes (pattern CompileNode, pattern FixedNode, downsweepCompat)
import Internal.Compat.GHC914 (edgeImportLevel, edgeTarget, mapMGM)
import Internal.Error (eitherMessages)
import Internal.ValidateNames (validateModuleNames)
import System.FilePath (splitExtension)
import System.OsPath.Extra (toOsPath)
import Types.Args (BuildPlanField (..))
import Types.BuildPlan (
  BuildPlan (..),
  BuildPlanEnv (..),
  BuildPlanJson (..),
  BuildPlanModule (..),
  Dep (..),
  ModuleKey,
  PackageDep (..),
  PackageKey (..),
  Preprocessor (..),
  moduleKey,
  packageKey,
  summaryModuleKey,
  )
import Types.CachedDeps (JsonFs (..))
import qualified Data.Text as Text
import Types.Imports (Import (..), ImportLevel, ImportUnit (..), Imports (..), singleImport)

#if MIN_VERSION_GLASGOW_HASKELL(9,14,0,0)

import GHC.Unit.Module.ModSummary (isTemplateHaskellOrQQNonBoot)

#else

import GHC.Unit.Module.Graph (isTemplateHaskellOrQQNonBoot)

#endif

#if defined(DOWNSWEEP_CACHE)

import GHC.Unit.Module.Graph (mgModSummaries)
import Internal.Compat.GHC914 (hscModuleGraph)

#endif

isBoot :: ModSummary -> Bool
isBoot summary = isBootSummary summary == IsBoot

modulePreprocessor :: HscEnv -> Preprocessor -> ModSummary -> IO Preprocessor
modulePreprocessor hsc_env globalPreprocessor summary
  | Just src <- ml_hs_file (ms_location summary)
  = runPipeline (hsc_hooks hsc_env) $ do
    let (_, suffix) = splitExtension src
        lit | Unlit _ <- startPhase suffix = True
            | otherwise = False
        pipe_env = mkPipeEnv StopPreprocess src Nothing NoOutputFile
    unlit_fn <- if lit then use (T_Unlit pipe_env hsc_env src) else pure src
    (dflags1, _, _) <- use (T_FileArgs hsc_env unlit_fn)
    let pp = pgm_F dflags1
    pure (if null pp then globalPreprocessor else Preprocessor (Just pp))
  | otherwise
  = pure globalPreprocessor

modulePackageDeps ::
  UniqMap UnitId PackageKey ->
  Map NodeKey Dep ->
  Set NodeKey ->
  [PackageDep]
modulePackageDeps unitNames deps keys =
  fmap packageDep $
  groupAllWith (.unit) $
  Map.elems $
  Map.restrictKeys deps keys
  where
    packageDep ds@(Dep {unit} :| _) =
      PackageDep {
        id = JsonFs unit,
        name = packageName unitNames unit,
        modules = [JsonFs name | Dep {name} <- toList ds]
      }

buildPlanModule ::
  BuildPlanEnv ->
  Map ModuleKey [String] ->
  (ModSummary, Set NodeKey) ->
  IO (ModuleKey, BuildPlanModule)
buildPlanModule env perModuleFlags (summary, depKeys) = do
  preprocessor <- modulePreprocessor env.hsc_env env.globalPreprocessor summary
  let bpModule = BuildPlanModule {
    source,
    sources = [source],
    boot = isBoot summary,
    modules,
    modulesBoot,
    packages = modulePackageDeps env.unitNames env.packageModules depKeys,
    thEnabled = isTemplateHaskellOrQQNonBoot summary,
    preprocessor,
    flags
  }
  pure (summaryModuleKey summary, bpModule)
  where
    source = toOsPath (msHsFilePath summary)
    flags = Map.findWithDefault [] (summaryModuleKey summary) perModuleFlags

    (modules, modulesBoot) = partitionEithers $ Map.elems $ Map.restrictKeys env.homeModules depKeys

-- | Each module's imports, one per edge of its node, in the shape of GHC's
-- @-dep-json@: modules of the build from the node's edges, with their levels
-- and boot files, and modules of units outside the build from the module's
-- own imports, as 'unitImports' resolves them with their levels. An edge to
-- such a unit names no module, so the module's imports are the only place to
-- find which of the unit's modules it imports at which level.
moduleImportsByKey ::
  -- | The session, whose active unit is the unit being planned.
  HscEnv ->
  -- | The unit's module graph: the edges of each module's node are its
  -- imports of modules of the build.
  ModuleGraph ->
  -- | Each module's imports from units outside the build, one per import,
  -- with the unit, the module and the import's level: the second component
  -- of each module's 'ExternalImports', from 'unitImports'.
  Map ModuleKey [(UnitId, ModuleName, ImportLevel)] ->
  Map ModuleKey Imports
moduleImportsByKey hsc_env graph external =
  Map.fromList [
    (key, homeImports deps <> foldMap externalImport (Map.findWithDefault [] key external))
    |
    CompileNode {deps, summary} <- mgModSummaries' graph,
    hscActiveUnitId hsc_env == ms_unitid summary,
    let key = summaryModuleKey summary
  ]
  where
    homeImports deps =
      mconcat [
        singleImport (JsonFs unit)
          Import {name = JsonFs name, level = edgeImportLevel edge, boot = bootness == IsBoot}
        |
        edge <- deps,
        NodeKey_Module (ModNodeKeyWithUid (GWIB name bootness) unit) <- [edgeTarget edge]
      ]

    externalImport (unit, name, level) =
      singleImport (JsonFs unit) Import {name = JsonFs name, level, boot = False}

-- | Each unit that the imports name, with its package name.
importUnits :: UniqMap UnitId PackageKey -> Map ModuleKey Imports -> [ImportUnit]
importUnits unitNames imports =
  [
    ImportUnit {unitId = JsonFs unit, package = Text.pack name}
    |
    unit <- Set.toList (Set.fromList [u | Imports m <- Map.elems imports, JsonFs u <- Map.keys m]),
    let PackageKey name = packageName unitNames unit
  ]

-- | Classify a module graph node for the build plan.
--
-- Module graphs contain several different node types.
-- The build plan's purpose is to provide dependency information between the project's modules to the external build
-- tool, so we're only interested in nodes that represent modules.
--
-- There are two subtypes of module node:
-- - Compile nodes, which represent modules that are intended to be compiled in a later action.
--   These contain a 'ModSummary' with the parsed AST and other data required for compilation.
-- - Fixed nodes, representing modules that are already built.
--   These only contain a 'ModLocation', through which their interface files may be located while compiling dependents.
--
-- Both need to be included in the build plan, since the build tool processes the dependencies of the entire unit even
-- when only parts of it have changed, and we don't want any inconsistencies between the two builds.
--
-- The results of this function are used to construct memory-efficient lookup indexes, which is why the return avoids
-- new, more expressive types:
--
-- - 'Nothing' is a node that's of no use to Buck.
--   Aside from Backpack and link nodes, these include fixed nodes in the unit for which we're constructing the build
--   plan, which isn't supported yet.
-- - 'Left' is a module belonging to the build plan (home) unit, containing the full 'ModSummary'.
-- - 'Right' is a module from a different unit, which is only required to resolve dependencies from the home unit.
--   If this module was present as a compile node (i.e. it was built earlier in the same process), it will be in the
--   shape of a 'ModSummary' as well.
--   If it was restored from cache as a fixed node, it will only provide its unit ID and module name.
--   That information is sufficient for the build plan.
--
-- In both cases, the return value also comprises the dependencies as a 'Set' of 'NodeKey'.
--
-- The data is shaped like it is because it allows 'buildPlanEnv' to partition the entirety of the modules.
buildPlanNode ::
  HscEnv ->
  ModuleGraphNode ->
  Maybe (Either (ModSummary, Set NodeKey) ((ModNodeKeyWithUid, Maybe ModSummary), Set NodeKey))
buildPlanNode hsc_env = \case
  CompileNode {deps, summary}
    | hscActiveUnitId hsc_env == ms_unitid summary
    -> Just (Left (summary, construct deps))
    | otherwise
    -> Just (Right ((msKey summary, Just summary), construct deps))
  -- TODO check if the later commit handles home unit modules here as well, or determine how it should be done
  FixedNode {deps, key = key@(ModNodeKeyWithUid _ unit)}
    | hscActiveUnitId hsc_env /= unit
    -> Just (Right ((key, Nothing), construct deps))
  _ -> Nothing
  where
    construct deps = Set.fromList (edgeTarget <$> deps)

-- | Convert a list of module metadata to a 'Map' using a value constructor function.
indexWith ::
  (ModNodeKeyWithUid -> Maybe ModSummary -> a) ->
  [(ModNodeKeyWithUid, Maybe ModSummary)] ->
  Map NodeKey a
indexWith f =
  Map.fromList . fmap \ (key, summary) -> (NodeKey_Module key, f key summary)

-- | Create a lookup index for all modules in the build plan home unit that allow sharing constructor closures for
-- memory efficiency.
-- This is indexed later with the 'NodeKey's from each module's dependency set.
--
-- For easier partioning, boot modules are wrapped in 'Right' and regular modules in 'Left'.
-- If 'indexWith' passes 'Nothing' for the 'ModSummary' argument to the callback, we're dealing with a fixed node.
localIndex :: [ModSummary] -> Map NodeKey (Either (ModuleKey, JsonFs ModuleName) (ModuleKey, JsonFs ModuleName))
localIndex =
  indexWith classifyFixedAndBoot
  .
  fmap \ summary -> (msKey summary, Just summary)
  where
    classifyFixedAndBoot ::
      ModNodeKeyWithUid ->
      Maybe ModSummary ->
      Either (ModuleKey, JsonFs ModuleName) (ModuleKey, JsonFs ModuleName)
    classifyFixedAndBoot (ModNodeKeyWithUid GWIB {gwib_mod} _) = \case
      Just summary -> classify summary (summaryModuleKey summary, JsonFs (ms_mod_name summary))
      Nothing -> Left (moduleKey gwib_mod, JsonFs gwib_mod)

    classify summary = if isBoot summary then Right else Left

-- | Create a lookup index for all units in the module graph that allow sharing constructor closures for memory
-- efficiency.
packageIndex :: [(ModNodeKeyWithUid, Maybe ModSummary)] -> Map NodeKey Dep
packageIndex =
  indexWith \ (ModNodeKeyWithUid (GWIB {gwib_mod = name}) unit) _ -> Dep {name, unit}

-- | Precompute lookup indexes and module metadata for the build plan.
--
-- JSON data structures for a module graph with thousands of modules and tens of thousands of dependencies can cause
-- significant memory overhead when each dependency allocates a fresh constructor closure, or even a string, if that
-- dependency is present in many modules.
--
-- To mitigate this, we create indexes of the data structures that are most commonly shared, like 'ModuleKey' and
-- 'PackageKey', so that they can be looked up and reused rather than recreated from the GHC types in 'ModuleGraph'.
--
-- The data for each module is constructed in 'buildPlanNode', which is then fed into 'localIndex' and 'packageIndex' to
-- create the lookup indexes.
-- In 'buildPlanModule', these indexes are then queried to replace the 'NodeKey' values from the 'ModuleGraph' with
-- those shared closures.
--
-- Aside from the 'BuildPlanEnv', this also returns the full set of nodes belonging to the home unit, as 'ModSummary'
-- and set of dependency 'NodeKey's.
buildPlanEnv ::
  HscEnv ->
  ModuleGraph ->
  (BuildPlanEnv, [(ModSummary, Set NodeKey)])
buildPlanEnv hsc_env graph =
  (env, local)
  where
    env = BuildPlanEnv {
      unitNames,
      homeUnitIds,
      homeModules = localIndex (fst <$> local),
      packageModules = packageIndex (fst <$> packages),
      ..
    }

    unitNames = packageKey <$> (hsc_units hsc_env).unitInfoMap

    homeUnitIds = unitEnv_keys hsc_env.hsc_unit_env.ue_home_unit_graph

    (local, packages) = partitionEithers (mapMaybe (buildPlanNode hsc_env) (mgModSummaries' graph))

    globalPreprocessor
      | let pp = pgm_F hsc_env.hsc_dflags
      , not (null pp)
      = Preprocessor (Just pp)
      | otherwise
      = Preprocessor Nothing

-- | Compute lookup indexes for a module graph and construct a JSON build plan payload for an external build tool for
-- all modules in the active home unit.
-- Look up all imports of modules that aren't present in the graph in the external package databases.
buildPlanModules ::
  (GhcMonad m) =>
  -- | The fields of the payload, as @--fields@ selects them. They also decide
  -- whether the imports outside the build are resolved, which
  -- 'FieldToolchainDeps', 'FieldPackageDeps' and 'FieldCache' need.
  Set BuildPlanField ->
  Map ModuleKey [String] ->
  Set UnitId ->
  HscEnv ->
  ModuleGraph ->
  m BuildPlanJson
buildPlanModules fields perModuleFlags staticUnits hsc_env graph = do
  external <-
    if includeExternalDeps
    then eitherMessages GhcDriverMessage =<< liftIO (unitImports env (fst <$> modules))
    else pure []
  let externalDeps = fst <$> external
      parts = Map.partitionWithKey (\ unit _ -> Set.member unit staticUnits) <$> externalDeps
      staticDeps = fmap (fmap ordNub) . fst <$> parts
      toolchainDeps = snd <$> parts
  bpModules <- Map.fromList <$> liftIO (traverse (buildPlanModule env perModuleFlags) modules)
  let imports = moduleImportsByKey hsc_env graph (snd <$> external)
  pure $
    assembleFields fields imports (importUnits env.unitNames imports) toolchainDeps
      (mergePackageDeps staticDeps bpModules)
  where
    (env, modules) = buildPlanEnv hsc_env graph

    includeExternalDeps =
      FieldToolchainDeps `elem` fields
      || FieldPackageDeps `elem` fields
      || FieldCache `elem` fields
      || FieldImports `elem` fields
      || FieldUnits `elem` fields
      || not (Set.null staticUnits)

downsweepWithCache :: HscEnv -> IO ([DriverMessages], ModuleGraph)

#if defined(DOWNSWEEP_CACHE)

downsweepWithCache hsc_env = do
  let cachedGraph = hscModuleGraph hsc_env
  downsweepCompat hsc_env (mgModSummaries cachedGraph) (Just cachedGraph) [] True

#else

downsweepWithCache hsc_env = downsweepCompat hsc_env [] Nothing [] True

#endif

-- | Disabling the backend, in conjunction with setting `ghcMode = MkDepend`, prevents
--   downsweep from performing TH dependency analysis, which is the external build tool's
--   responsibility.
useNoBackend :: HscEnv -> HscEnv
useNoBackend hsc_env =
  let dflags = hsc_dflags hsc_env
   in hsc_env { hsc_dflags = dflags {backend = noBackend}}

-- | Add the per-module flags to each module's 'ms_hspp_opts' in the module graph.
addPerModuleFlagsToModuleGraph
  :: GhcMonad m => Map.Map ModuleKey [String] -> ModuleGraph -> m ModuleGraph
addPerModuleFlagsToModuleGraph perModuleFlags mg0 =
  if Map.null perModuleFlags then
    pure mg0
  else do
    hsc_env <- getSession
    liftIO $ flip mapMGM mg0 $ \summary ->
      case Map.lookup (summaryModuleKey summary) perModuleFlags of
        Just flags -> do
          (dflags, _, _) <- GHC.parseDynamicFlags
             hsc_env.hsc_logger
             (GHC.ms_hspp_opts summary)
             (map GHC.noLoc flags)
          pure summary {GHC.ms_hspp_opts = dflags}
        _ -> pure summary

buildPlanForTargets ::
  GhcMonad m =>
  Set BuildPlanField ->
  Map ModuleKey [String] ->
  Set UnitId ->
  [Target] ->
  m BuildPlan
buildPlanForTargets fields perModuleFlags staticUnits targets = do
  GHC.setTargets targets
  (errs, graph0) <- withSession (liftIO . downsweepWithCache . useNoBackend)
  graph <- addPerModuleFlagsToModuleGraph perModuleFlags graph0
  hsc_env <- getSession
  liftIO (validateModuleNames hsc_env graph)
  let msgs = unionManyMessages errs
  unless (isEmptyMessages msgs) $ throwErrors (fmap GhcDriverMessage msgs)
  json <- buildPlanModules fields perModuleFlags staticUnits hsc_env graph
  pure BuildPlan {graph, json}

buildPlanForSources ::
  GhcMonad m =>
  Set BuildPlanField ->
  Map ModuleKey [String] ->
  Set UnitId ->
  [FilePath] ->
  m BuildPlan
buildPlanForSources fields perModuleFlags staticUnits srcs = do
  targets <- for srcs \ src -> GHC.guessTarget src Nothing Nothing
  buildPlanForTargets fields perModuleFlags staticUnits targets
