{-# LANGUAGE CPP #-}

module Internal.Cache.Metadata (
    addHomeUnitTo,
    loadCachedDepUnits,
    loadCachedHomeUnit,
    readParseGHCArgs,
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async (forConcurrently)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (bracket_, throwIO)
import Control.Monad (foldM, (>=>))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Strict (StateT (..), get, modify, modifyM)
import Data.Aeson (eitherDecodeFileStrict')
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Coerce (coerce)
import Data.Foldable (fold, traverse_)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import Data.Traversable (for)
import Data.Tuple (swap)
import qualified GHC as GHC
import GHC (DynFlags (..), IsBootInterface (..), ModuleName)
import GHC.Driver.Env (HscEnv (..), hscSetActiveUnitId)
import GHC.Driver.Errors.Types (DriverMessages, GhcMessage (..))
import GHC.Driver.Make (ModNodeKeyWithUid (..), summariseFile)
import GHC.Driver.Session (updatePlatformConstants)
import GHC.Driver.Config.Finder (initFinderOpts)
import GHC.Types.SourceError (throwErrors)
import GHC.Types.SourceFile (HscSource (HsSrcFile))
import GHC.Unit (GenWithIsBoot (..), HomeUnit, UnitDatabase, UnitId (..), UnitState)
import GHC.Unit.Env (HomeUnitEnv (..), UnitEnv (..), updateHug)
import GHC.Unit.Finder (addHomeModuleToFinder, mkHomeModLocation)
import GHC.Unit.Home (GenHomeUnit (DefiniteHomeUnit))
import GHC.Unit.Home.Graph (unitEnv_insert, unitEnv_keys)
import GHC.Unit.Home.PackageTable (emptyHomePackageTable)
import GHC.Unit.Module.Graph (ModuleGraphNode (..), ModuleNodeInfo (..), NodeKey (..), mnKey)
import GHC.Utils.Outputable (comma, hcat, ppr, punctuate, quotes, text, (<+>))
import Internal.Compat.GHC914 (externalUnitNodes, levelledEdges, levelledExternalUnitEdges)
import Internal.Compat.UnitIndex (initUnits)
import Internal.DynFlags (buckLocation, parseFlags, setupPath)
import Internal.DynFlags.Parse (parseDynFlags)
import Internal.DynFlags.PkgDbPrepass (applyPackageDbFlags, splitPackageDbFlags)
import Internal.Error (eitherMessages, unknownErrors)
import Internal.Log (logDebugD, logTimed, logTimedD)
import Internal.State (updateMakeState)
import Internal.State.ExtraLibs (recordExtraLibs, stripLibraryInputs)
import qualified Internal.State.Make as Make
import Internal.State.Make (insertUnitEnv, rebuildModuleGraph, storeFixedNodeFlags, storeModuleGraphNodes)
import System.OsPath.Extra (OsPath, fromOsPath)
import System.OsPath.Extra (splitExtension)
import Types.BuckArgs (CachedBuckArgs (..), parseCachedBuckArgs)
import Types.CachedDeps (
  CachedBuildPlan (..),
  CachedBuildPlans (..),
  CachedModule (..),
  CachedUnit (..),
  JsonFs (..),
  legacyCachedModule,
  )
import Types.Imports (Import (..), importsToList)
import Types.FeatureFlags (Feature (..))
import Types.Settings (Settings (..), featureOn)
import Types.Log (Logger (..))
import Types.State (WorkerState (..))


-- | Add a fresh 'HomeUnitEnv' to the home unit graph using the supplied unit state and dependencies.
insertHomeUnit ::
  UnitId ->
  DynFlags ->
  [UnitDatabase UnitId] ->
  UnitState ->
  HomeUnit ->
  UnitEnv ->
  IO UnitEnv
insertHomeUnit unit dflags dbs unit_state home_unit unit_env = do
  hpt <- emptyHomePackageTable
  pure (updateHug (unitEnv_insert unit (hue hpt)) unit_env) {
    ue_platform = targetPlatform dflags,
    ue_namever = ghcNameVersion dflags
  }
  where
    hue homeUnitEnv_hpt = HomeUnitEnv {
      homeUnitEnv_units = unit_state,
      homeUnitEnv_unit_dbs = Just dbs,
      homeUnitEnv_dflags = dflags,
      homeUnitEnv_hpt,
      homeUnitEnv_home_unit = Just home_unit
    }

-- | Create a new home unit using the supplied 'DynFlags'.
-- This allows specifying a set of home units that differ from the currently present units, to allow concurrent cache
-- restoration.
initUnitsAndPlatform ::
  HscEnv ->
  DynFlags ->
  Set UnitId ->
  IO (DynFlags, [UnitDatabase UnitId], UnitState, HomeUnit)
initUnitsAndPlatform hsc_env dflags0 allUnitIds = do
  (dbs, unit_state, home_unit, mconstants) <- initUnits hsc_env dflags0 allUnitIds
  dflags1 <- updatePlatformConstants dflags0 mconstants
  pure (dflags1, dbs, unit_state, home_unit)

-- | Create a new home unit using the supplied 'DynFlags'.
initHomeUnit :: HscEnv -> DynFlags -> UnitId -> UnitEnv -> IO UnitEnv
initHomeUnit hsc_env dflags0 unit unit_env = do
  (dflags1, dbs, unit_state, home_unit) <- initUnitsAndPlatform hsc_env dflags0 allUnitIds
  insertHomeUnit unit dflags1 dbs unit_state home_unit unit_env
  where
    allUnitIds = unitEnv_keys (ue_home_unit_graph unit_env)

-- | Add a new home unit to the given session using the provided 'DynFlags'.
-- The flags have been constructed from Buck CLI args passed to the metadata step, which, crucially, contain the package
-- DB arguments for dependencies.
addHomeUnitTo :: HscEnv -> DynFlags -> IO (HscEnv, UnitId)
addHomeUnitTo hsc_env dflags = do
  unit_env <- initHomeUnit hsc_env dflags unit hsc_env.hsc_unit_env
  pure (hsc_env {hsc_unit_env = unit_env}, unit)
  where
    unit = dflags.homeUnitId_

decodeJsonBuildPlan :: OsPath -> IO CachedUnit
decodeJsonBuildPlan =
  eitherDecodeFileStrict' . fromOsPath >=> \case
    Right a -> pure a
    Left err -> throwIO (userError err)

-- | Construct a 'ModuleGraphNode' from data obtained from the Buck cache and add its location to the @Finder@.
--
-- If GHC has fixed module graph nodes ('useFixedNodes'), those are constructed as stubs without a
-- 'GHC.ModSummary', deferring the (potentially expensive) call to 'summariseFile' until a compile action actually
-- requests a summary for that specific module (see 'Internal.Compile.Make.lookupSummary'). Otherwise, a full node is
-- constructed eagerly here.
--
-- Per-module GHC flags (e.g. from @per_module_plugins@) can't be applied to a fixed node directly, since it has no
-- 'GHC.ModSummary' yet. Instead, whenever such flags are non-empty, this returns them alongside the node's 'NodeKey'
-- so the caller can stash them in 'Types.State.Make.MakeState.fixedNodeFlags', where they will be picked up and
-- applied lazily once (and if) a summary is actually computed for that module.
loadCachedModule ::
  Bool ->
  HscEnv ->
  UnitId ->
  JsonFs ModuleName ->
  CachedModule ->
  IO (ModuleGraphNode, Maybe (NodeKey, NonEmpty String))
loadCachedModule
  useFixedNodes
  hsc_env
  unit
  (JsonFs modName)
  CachedModule {source, flags, imports} = do
  (node, flagsEntry) <- createNode source modName
  pure (ModuleNode (levelledEdges moduleDeps ++ unitDeps) node, flagsEntry)
  where
    -- Each import is an edge at its level, so the restored node has the
    -- edges of the node GHC builds. Boot imports are not restored: a unit's
    -- boot modules come back as ordinary modules, under their keys with the
    -- suffix @-boot@.
    restored =
      [
        (depUnit, name, level)
        |
        (JsonFs depUnit, Import {name = JsonFs name, level, boot = False}) <- importsToList imports
      ]

    -- Edges to modules of the build: of this unit, or of a home unit restored before it.
    moduleDeps =
      Set.fromList
        [
          (level, NodeKey_Module (ModNodeKeyWithUid (GWIB depName NotBoot) depUnit))
          |
          (depUnit, depName, level) <- restored,
          inBuild depUnit
        ]

    -- Edges to the units outside the build that the module imports, whose
    -- nodes 'externalUnitNodes' adds.
    unitDeps =
      foldMap (uncurry (flip levelledExternalUnitEdges))
        (Set.fromList [(depUnit, level) | (depUnit, _, level) <- restored, not (inBuild depUnit)])

    inBuild depUnit =
      depUnit == unit || Set.member depUnit (unitEnv_keys hsc_env.hsc_unit_env.ue_home_unit_graph)

    createNode src name
      | useFixedNodes
      = do
        node <- createNodeFixed src name
        let mflags = do
              neFlags <- NonEmpty.nonEmpty flags
              Just (NodeKey_Module (mnKey node), neFlags)
        pure (node, mflags)
      | otherwise
      = do
        node <- createNodeCompile src
        pure (node, Nothing)

    createNodeFixed src name = do
      _ <- addHomeModuleToFinder hsc_env.hsc_FC (DefiniteHomeUnit unit Nothing) name location HsSrcFile
      pure $ ModuleNodeFixed (ModNodeKeyWithUid (GWIB name NotBoot) unit) location
      where
        fopts = initFinderOpts (hsc_dflags hsc_env)
        (basename, extension) = splitExtension src
        location = mkHomeModLocation fopts name basename extension HsSrcFile

    createNodeCompile src = ModuleNodeCompile <$> createNodeLegacy src

    createNodeLegacy src = do
      summResult <- summariseFile hsc_env (DefiniteHomeUnit unit Nothing) mempty (fromOsPath src) Nothing Nothing
      summary <- eitherMessages GhcDriverMessage summResult

      -- Apply per-module GHC flags.
      (dflags', _, _) <- GHC.parseDynamicFlags
          hsc_env.hsc_logger
          (GHC.ms_hspp_opts summary)
          (map GHC.noLoc flags)
      pure summary {GHC.ms_hspp_opts = dflags'}


-- | Restore non-GHC state from the Buck cache.
-- Command line arguments interpreted directly by the worker aren't part of the unit args, but they can yet influence
-- the behavior of unit state restoration from cache.
--
-- At the moment, this only includes the @$PATH@ variable, which is relevant even when restoring the module graph from
-- cache because we're parsing the source code, which might include executing preprocessors.
loadCachedArgs ::
  OsPath ->
  StateT WorkerState IO ()
loadCachedArgs path = do
  cachedArgs <- liftIO $ readFile (fromOsPath path)
  case parseCachedBuckArgs (lines cachedArgs) of
    Right args -> modifyM (setupPath args.cachedBinPath)
    Left err -> liftIO $ throwIO (userError err)

-- | Ensure there are no positional args that are remaining and not parsed yet up to this point.
--   If exists, error with Left case.
ensureNoPositionalArgs :: (DynFlags, [ByteString]) -> Either DriverMessages DynFlags
ensureNoPositionalArgs = \case
  (dflags, []) -> Right dflags
  (dflags, args) -> Left (unknownErrors (Just "worker") dflags (argsError args))
  where
    argsError args =
      text "Found positional args when restoring unit state from cache:"
      <+>
      hcat (punctuate comma (text . Text.unpack . decodeUtf8 <$> args))

-- | Cached CLI args for a unit.
--
-- This function is separated so that we can parallelize CLI arg parsing part.
readParseGHCArgs ::
  Bool ->
  HscEnv ->
  DynFlags ->
  OsPath ->
  IO DynFlags
readParseGHCArgs parseFast hsc_env0 dflags0 args_file
  | parseFast = do
    args <- BS.readFile (fromOsPath args_file)
    -- TODO: for correctness, we may need to ensure there are no positional args left
    -- by ensureNoPositionalArgs, but this needs to be adjusted with client implementation.
    either (throwErrors . fmap GhcDriverMessage) pure (fst <$> parseDynFlags dflags0 args)
  | otherwise = do
    args <- BS.readFile (fromOsPath args_file)
    let lines' = BS8.lines args
    -- Most of a unit's arguments are usually package databases. Keep them
    -- away from GHC's parser if they can all be recognised, and parse
    -- everything as before otherwise.
    case splitPackageDbFlags lines' of
      Just (dbs, rest) -> applyPackageDbFlags dbs <$> parse rest
      Nothing -> parse lines'
  where
    parse lines' = do
      (dflags1, _, _, _) <-
        parseFlags dflags0 hsc_env0.hsc_logger (buckLocation . Text.unpack . decodeUtf8 <$> lines')
      pure dflags1

loadCachedModules ::
  Bool ->
  HscEnv ->
  UnitId ->
  CachedUnit ->
  IO [(ModuleGraphNode, Maybe (NodeKey, NonEmpty String))]
loadCachedModules useFixedNodes hsc_env unit cachedUnit =
  traverse (uncurry (loadCachedModule useFixedNodes hsc_env unit)) (unitModules unit cachedUnit)

-- | The modules of a cached unit: the worker's cache entries, or else the
-- modules that buck2-haskell's own metadata tool recorded for a unit built
-- without the worker, as cache entries.
unitModules :: UnitId -> CachedUnit -> [(JsonFs ModuleName, CachedModule)]
unitModules unit CachedUnit {build_plan, cache} =
  Map.toList (fold (cache <|> fmap (legacyCachedModule (JsonFs unit)) <$> build_plan))

-- | Restore the unit state and module graph from the external cache.
--
-- The cached data consists of a simple list of GHC command line arguments that can recreate the unit state, as well as
-- the module graph produced by a previous metadata request.
loadCachedHomeUnit ::
  Logger ->
  Bool ->
  Bool ->
  HscEnv ->
  UnitId ->
  (CachedUnit, DynFlags) ->
  StateT WorkerState IO HscEnv
loadCachedHomeUnit logger useFixedNodes useIncrModGraph hsc_env0 unit (cachedUnit, dflags) =
  logTimedD logger (text "Loading cached home unit" <+> quotes (ppr unit)) do
    traverse_ loadCachedArgs cachedUnit.unit_buck_args
    hsc_env2 <- liftIO do
      (hsc_env1, _) <- addHomeUnitTo hsc_env0 (stripLibraryInputs dflags)
      pure (hscSetActiveUnitId unit hsc_env1)

    modify (updateMakeState (recordExtraLibs unit dflags . insertUnitEnv hsc_env2))
    results <- liftIO $ loadCachedModules useFixedNodes hsc_env2 unit cachedUnit
    let (nodes, flagEntries) = unzip results
    modify (updateMakeState (storeFixedNodeFlags (catMaybes flagEntries) . rebuildModuleGraph useIncrModGraph . storeModuleGraphNodes (nodes <> externalUnitNodes hsc_env2)))
    pure hsc_env2

-- | Intermediate result of the concurrent loading phase.
data PreparedUnit =
  PreparedUnit {
    unitId :: UnitId,
    dflags :: DynFlags,
    dbs :: [UnitDatabase UnitId],
    unitState :: UnitState,
    homeUnit :: HomeUnit,
    moduleEntries :: [(JsonFs ModuleName, CachedModule)],
    buckArgs :: Maybe OsPath
  }

insertPreparedUnit :: Logger -> HscEnv -> PreparedUnit -> StateT WorkerState IO HscEnv
insertPreparedUnit logger hsc_env pu = do
  settings <- (.settings) <$> get
  logDebugD logger (text "Loading cached unit" <+> quotes (ppr pu.unitId))
  traverse_ loadCachedArgs pu.buckArgs
  hsc_env2 <- liftIO do
    unit_env <-
      insertHomeUnit pu.unitId (stripLibraryInputs pu.dflags) pu.dbs pu.unitState pu.homeUnit
        hsc_env.hsc_unit_env
    let hsc_env1 = hsc_env {hsc_unit_env = unit_env}
    pure (hscSetActiveUnitId pu.unitId hsc_env1)

  modify (updateMakeState (recordExtraLibs pu.unitId pu.dflags . insertUnitEnv hsc_env2))
  results <- liftIO $ traverse (uncurry (loadCachedModule (featureOn FeatureFixedNodesCache settings) hsc_env2 pu.unitId)) pu.moduleEntries
  let (nodes, flagEntries) = unzip results
  modify (updateMakeState (storeFixedNodeFlags (catMaybes flagEntries) . storeModuleGraphNodes (nodes <> externalUnitNodes hsc_env2)))
  pure hsc_env2

loadCachedBuildPlan ::
  HscEnv ->
  DynFlags ->
  Settings ->
  Set UnitId ->
  CachedBuildPlan ->
  IO (Maybe PreparedUnit)
loadCachedBuildPlan hsc_env1 dflags0 settings allUnitIds CachedBuildPlan {name = JsonFs unitId, build_plan} = do
  cachedUnit@CachedUnit {unit_args} <- decodeJsonBuildPlan build_plan
  for unit_args \ argsFile -> do
    dflags1 <- readParseGHCArgs (featureOn FeatureFlagParser settings) hsc_env1 dflags0 argsFile
    (dflags2, dbs, unitState, homeUnit) <- initUnitsAndPlatform hsc_env1 dflags1 allUnitIds
    let moduleEntries = unitModules unitId cachedUnit
    pure PreparedUnit {
      unitId,
      dflags = dflags2,
      dbs,
      unitState,
      homeUnit,
      moduleEntries,
      buckArgs = cachedUnit.unit_buck_args
    }

-- | Determine the set of build plans that need to be restored from cache because they aren't present in the state's
-- unit env; as well as the set of unit IDs that will be present after restoration.
--
-- Preserves the dependency order of cached units in @missingPlans@.
compareUnits :: HscEnv -> [CachedBuildPlan] -> (Set UnitId, [CachedBuildPlan])
compareUnits hsc_env buildPlans =
  (total, missingPlans)
  where
    total = Set.union known (Set.fromList missing)

    missing = coerce [name | CachedBuildPlan {name} <- missingPlans]

    missingPlans = filter planMissing buildPlans

    planMissing CachedBuildPlan {name = JsonFs unit} = not (Set.member unit known)

    known = unitEnv_keys (ue_home_unit_graph hsc_env.hsc_unit_env)

-- | Process build plans concurrently, limiting the number of threads to the number of CPUs.
processConcurrent :: (CachedBuildPlan -> IO (Maybe PreparedUnit)) -> [CachedBuildPlan] -> IO [Maybe PreparedUnit]
processConcurrent f plans = do
  threads <- getNumCapabilities
  sem <- newQSem threads
  forConcurrently plans \ plan ->
    bracket_ (waitQSem sem) (signalQSem sem) (f plan)

-- | Restore the unit state and module graph for each unit in cache that isn't present in the unit env.
--
-- Phase 1 (concurrent): For each absent unit, decode JSON, parse GHC args, and run 'initUnits'.
-- This is safe because 'initUnits' only reads DynFlags and package DBs; it doesn't modify the 'UnitEnv'.
-- We pre-compute the full set of home unit IDs to avoid the sequential dependency.
--
-- Phase 2 (sequential): Insert prepared units into the 'UnitEnv', build graph nodes, store module graphs.
--
-- Phase 3: Derive GHC's 'ModuleGraph' from the accumulated node index, once for the whole batch.
loadCachedDepUnits ::
  Logger ->
  DynFlags ->
  CachedBuildPlans ->
  (WorkerState, HscEnv) ->
  IO (WorkerState, HscEnv)
loadCachedDepUnits logger dflags0 (CachedBuildPlans buildPlans) (state0, hsc_env0) =
  logTimed logger "Loading cached dep units" $ fmap swap do
    let (total, missing) = compareUnits hsc_env1 buildPlans
    prepared <- catMaybes <$> traverser (loadCachedBuildPlan hsc_env1 dflags0 settings total) missing
    (hsc_env2, state1) <- runStateT (foldM (insertPreparedUnit logger) hsc_env1 prepared) state0
    pure (hsc_env2, updateMakeState (Make.rebuildModuleGraph (featureOn FeatureIncrModGraph settings)) state1)
  where
    hsc_env1 = Make.loadState hsc_env0 state0.make

    traverser = if (featureOn FeatureConcurrentInitUnits settings) then processConcurrent else traverse

    settings = state0.settings
