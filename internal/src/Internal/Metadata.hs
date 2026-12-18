{-# LANGUAGE CPP #-}

module Internal.Metadata where

import Control.Concurrent (readMVar, modifyMVar)
import Control.Monad (unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.Foldable (for_, traverse_)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List.NonEmpty (toList)
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
import GHC (
  DynFlags (..),
  Ghc,
  GhcException (..),
  GhcMode (..),
  ModuleGraph,
  getSession,
  getSessionDynFlags,
  setSession,
  )
import GHC.Driver.Env (HscEnv (..), hscActiveUnitId, hscSetActiveUnitId, hscUpdateLoggerFlags)
import GHC.Driver.Monad (modifySession, withSession, withTempSession)
import GHC.Unit (UnitId)
import GHC.Utils.Panic (throwGhcExceptionIO)
import Internal.BuildPlan (buildPlanForSources)
import Internal.BuildPlan.Json (writeBuildPlanWith)
import Internal.Cache.Metadata (addHomeUnitTo, loadCachedDepUnits)
import Internal.DynFlags (updateActiveUnitFlags)
import Internal.Log (logTimed)
import Internal.Metadata.Static (prepareStaticSession)
import Internal.Session (runSession, withDynFlags, withGhcInSession)
import Internal.State (updateMakeStateVar)
import Internal.State.ExtraLibs (recordExtraLibs, stripLibraryInputs)
import Internal.State.Make (insertUnitEnv, loadState, storeModuleGraph)
import Internal.State.Stats (logMemStats)
import Internal.State.UnitIndex (restoreUnitIndex)
import System.Directory (createDirectoryIfMissing)
import qualified System.File.OsPath as OsPath
import System.OsPath.Extra (OsPath, toOsPath)
import Types.Api (Event (..), Events (..), targetFromWorkerSpec)
import Types.Args (Args (..), buildPlanAll)
import Types.BuildPlan (BuildPlan (..))
import Types.CachedDeps (CachedBuildPlans)
import Types.Env (Env (..))
import Types.FeatureFlags (Feature (..))
import Types.Settings (featureOn)
import Types.Log (Logger (..))
import Types.State (WorkerState (..))
import Types.Target (TargetSpec (..), UnitTarget (..))

-- NOTE: Currently, our supported custom GHC compilers (based on 9.10 and 9.14)
--       have the dep-json extension. We plan to merge this into GHC HEAD.
-- TODO: But the worker is not supposed to use depJSON from GHC any more.
--       We should remove the use of "depJSON" at all.
--
-- import GHC (ModSummary)
--
-- depJSON :: DynFlags -> Maybe FilePath
-- depJSON _ = Nothing
--
-- ms_opts :: ModSummary -> [String]
-- ms_opts _ = []

-- | When the build plan validates imports, it calls a GHC function that requires interface files to exist, unless
-- @finder_bypassHiFileCheck@ in the @FinderOpts@ is 'False'.
-- @initFinderOpts@ uses @ghcMode@ to determine the value of that flag.
metadataTempSession :: HscEnv -> HscEnv
metadataTempSession =
  updateActiveUnitFlags \ d -> d {ghcMode = MkDepend}

-- | Add a new home unit to the current session using the provided 'DynFlags'.
-- The flags have been constructed from Buck CLI args passed to the metadata step, which, crucially, contain the package
-- DB arguments for dependencies.
--
-- The unit enters the session without its @-l@ options, which
-- 'computeMetadata' records in the state instead.
-- See "Internal.State.ExtraLibs".
addHomeUnit :: DynFlags -> Ghc UnitId
addHomeUnit dflags = do
  hsc_env <- getSession
  (hsc_env1, unit) <- liftIO $ addHomeUnitTo hsc_env (stripLibraryInputs dflags)
  setSession hsc_env1
  pure unit

-- | Initialize the home unit env for this target and restore the module graphs computed previously for other units.
--
-- This part is the most significant difference that the make worker has from GHC make mode, since it never happens
-- natively that units are added incrementally.
-- Therefore, this is a relatively delicate procedure that hasn't been fully optimized yet.
--
-- We especially want to take care that the command line flags aren't applied to the base session before we initialize
-- the home unit in order to replicate what GHC does in @initMulti@.
prepareMetadataSession :: Env -> DynFlags -> Ghc UnitId
prepareMetadataSession env dflags = do
  state <- liftIO $ readMVar env.state
  modifySession \ hsc_env -> loadState hsc_env state.make
  unit <- addHomeUnit dflags
  setActiveUnit unit
  pure unit

setActiveUnit :: UnitId -> Ghc ()
setActiveUnit unit = modifySession (hscUpdateLoggerFlags . hscSetActiveUnitId unit)

-- | Initialize the home unit env for a metadata request whose dependency units were provided statically.
--
-- Dependency units are made visible as external packages through a synthetic package database.
prepareStaticMetadataSession :: Env -> CachedBuildPlans -> DynFlags -> Ghc (UnitId, Set UnitId)
prepareStaticMetadataSession env plans dflags = do
  state <- liftIO $ readMVar env.state
  modifySession (restoreUnitIndex state.make)
  hsc_env0 <- getSession
  (hsc_env1, staticUnits) <- liftIO (prepareStaticSession plans hsc_env0)
  setSession hsc_env1
  unit <- addHomeUnit dflags
  setActiveUnit unit
  pure (unit, staticUnits)

-- | Whether the unit's state should not be persisted after its metadata step.
--
-- Binaries have no consumers in other units' metadata steps.
-- The module graph computed against static dependency units must not leak into the shared state.
transientUnit :: Env -> Bool
transientUnit env = env.args.isBinary || isJust env.args.staticBuildPlans

resolveDepJson :: HscEnv -> Maybe OsPath -> Ghc OsPath
resolveDepJson hsc_env path =
  case (path, toOsPath <$> depJSON hsc_env.hsc_dflags) of
    (Just new, Just old)
      | new == old -> pure new
      | otherwise -> do
        liftIO $ OsPath.writeFile old mempty
        pure new
    (Just new, Nothing) -> pure new
    (Nothing, Just old) -> pure old
    (Nothing, Nothing) -> missingDepJson
  where
    missingDepJson =
      liftIO $ throwGhcExceptionIO (ProgramError "Metadata called without --build-plan or -dep-json")

-- | Dispatch build plan computation and writing the metadata JSON based on the flag 'legacyMkDepend'.
--
-- If set, run 'doMkDependHS', otherwise use the new customized version that calls @downsweep@ and constructs the JSON
-- without handling the Makefile argument.
--
-- If both the new and old CLI argument for the JSON path was specified, write an empty file to the old path if it
-- differs to satisfy Buck.
--
-- We need to use a temporary session because 'doMkDependHS' uses some custom settings that we don't want to leak,
-- though it's not been thoroughly tested what precisely the impact is.
writeMetadata ::
  Args ->
  Set UnitId ->
  [String] ->
  Ghc ModuleGraph
writeMetadata args staticUnits srcs = do
  withTempSession metadataTempSession do
    hsc_env <- getSession
    writeLegacyMakefile hsc_env
    depJson <- resolveDepJson hsc_env args.buildPlan
    plan <- buildPlanForSources fields args.perModuleFlags staticUnits srcs
    liftIO $ writeBuildPlanWith args depJson plan
    pure plan.graph
  where
    fields = Set.fromList (toList (fromMaybe buildPlanAll args.fields))

    writeLegacyMakefile hsc_env =
      when (not (null hsc_env.hsc_dflags.depMakefile)) do
        liftIO $ writeFile hsc_env.hsc_dflags.depMakefile ""

-- | Run downsweep and merge the resulting module graph into the cached graph.
-- This is executed for the metadata step, which natively only calls 'doMkDependHS'.
-- Since that function doesn't give us access to the module graph in its original shape, we inline it into this project
-- to exfiltrate the graph.
--
-- Before downsweep, we also create a fresh @Finder@ to prevent 'doMkDependHS' from polluting the cache with entries
-- with different compilation ways and restore the previous unit env so dependencies are visible.
computeMetadata :: Events -> Env -> IO (Bool, Maybe TargetSpec)
computeMetadata events env = do
  started <- newIORef Nothing
  res <- runMaybeT do
    () <- MaybeT $ runSession env \ _ -> do
      dflags <- getSessionDynFlags
      for_ env.args.cachedBuildPlans \ bp ->
        withSession \ hsc_env ->
          liftIO $ modifyMVar env.state \ state -> loadCachedDepUnits env.log dflags bp (state, hsc_env)
      pure (Just ())
    logTimed env.log "Computing module graph" do
      MaybeT $ runSession env $ withDynFlags \ dflags srcs -> do
        (unit, staticUnits) <- prepareSession dflags
        let target = TargetUnit (UnitTarget unit)
        liftIO $ env.log.setTarget target
        liftIO do
          writeIORef started (Just target)
          for_ (targetFromWorkerSpec target) \ uiTarget ->
            events.publish \ requestId -> CompileStart {target = uiTarget, debuggable = False, process = False, requestId}
        settings <- (.settings) <$> liftIO (readMVar env.state)
        module_graph <- writeMetadata env.args staticUnits (fst <$> srcs)
        hsc_env <- getSession
        liftIO do
          -- The unit and its module graph nodes enter the state in one step.
          -- A request that restores cached units skips the units of the
          -- state's home unit graph, so a unit stored there before its nodes
          -- would leave that request with a module graph that lacks them.
          unless (transientUnit env) do
            updateMakeStateVar env.state $
              storeModuleGraph (featureOn FeatureIncrModGraph settings) module_graph
              . recordExtraLibs (hscActiveUnitId hsc_env) dflags
              . insertUnitEnv hsc_env
          for_ dflags.stubDir \ stubdir -> do
            env.log.debug ("Creating stubdir: " <> Text.pack stubdir)
            createDirectoryIfMissing False stubdir
        pure (Just target)
  readIORef started >>= traverse_ \ spec -> do
    logged <- env.log.peek
    for_ (targetFromWorkerSpec spec) \ uiTarget ->
      events.publish \ requestId ->
        CompileEnd {
          target = uiTarget,
          exitCode = if isJust res then 0 else 1,
          stderr = Text.unpack (Text.unlines logged),
          result = Nothing,
          maxMemory = Nothing,
          noMain = False,
          requestId
        }
  logMemStats "after metadata" env.log
  pure (isJust res, res)
  where
    prepareSession dflags =
      case env.args.staticBuildPlans of
        Just plans -> prepareStaticMetadataSession env plans dflags
        Nothing -> do
          unit <- prepareMetadataSession env dflags
          pure (unit, mempty)

-- | Simplified metadata computation for the proxy executable.
-- Skips cache restoration and persistent worker state, directly computing and writing the build plan.
proxyMetadata :: Env -> IO Bool
proxyMetadata env =
  fmap isJust $ runSession env $ withGhcInSession \ srcs ->
    Just () <$ writeMetadata env.args mempty (fst <$> srcs)
