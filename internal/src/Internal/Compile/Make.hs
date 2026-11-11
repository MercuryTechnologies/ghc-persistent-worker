{-# LANGUAGE PatternSynonyms #-}

module Internal.Compile.Make where

import Control.Concurrent.MVar (MVar, readMVar)
import Control.Exception (finally)
import Data.Function ((&))
import Data.List.NonEmpty qualified as NonEmpty
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Map.Strict as Map
import qualified GHC
import GHC (
  DynFlags (..),
  GeneralFlag (..),
  Ghc,
  GhcException (..),
  GhcMode (CompManager),
  GhcMonad (..),
  IsBootInterface (..),
  ModIface,
  ModLocation (..),
  pattern ModLocation,
  ModSummary (..),
  Module,
  gopt,
  mgLookupModule,
  )
import GHC.Driver.DynFlags (gopt_set)
import GHC.Driver.Env (HscEnv (..), hscInsertHPT)
import GHC.Driver.Errors.Types (GhcMessage (..))
import GHC.Driver.Make (summariseFile)
import GHC.Driver.Pipeline (compileOne)
import GHC.Unit.Env (ue_unsafeHomeUnit)
import GHC.Unit.Home.ModInfo (HomeModInfo (..), emptyHomeModInfoLinkable)
import GHC.Unit.Module.Graph (ModuleNodeInfo (..), NodeKey (..), mnKey)
import GHC.Utils.Monad (MonadIO (..))
import GHC.Utils.Outputable (ppr, showPprUnsafe, text, (<+>))
import GHC.Utils.Panic (throwGhcExceptionIO)
import GHC.Utils.TmpFs (TmpFs, cleanCurrentModuleTempFiles, keepCurrentModuleTempFiles)
import Internal.Compat.GHC914 (hscModuleGraph)
import Internal.Compile.Phase (withPhaseEvents, withTaskEvents)
import Internal.Compile.TopEnv (withFullTopEnv)
import Internal.Debug (pprModuleFull)
import Internal.DynFlags (mkTargetAsInterpreted, modifyGlobalFlags)
import Internal.Error (eitherMessages, noteGhc)
import Internal.Log (logTimedD)
import Internal.State.ExtraLibs (initializePlugins, prepareLoader, withLibraryLoading)
import System.OsPath.Extra (fromOsPath)
import Types.Api (Events)
import Types.Env (Env (..))
import Types.Log (Logger (..))
import Types.State (WorkerState (..))
import Types.State.Make (FixedNodeFlags, MakeState (..))
import Types.Target (ModuleTarget (..), Target (..), TargetSpec (..))

-- | Update the location of the result of @summariseFile@ to point to the locations specified on the command line, since
-- these are placed in the source file's directory by that function.
setHiLocation :: HscEnv -> ModSummary -> ModSummary
setHiLocation
  HscEnv {hsc_dflags = DynFlags {outputHi = Just ml_hi_file, outputFile_ = Just ml_obj_file}}
  summ@ModSummary {ms_location = ModLocation {ml_obj_file = _, ml_hi_file = _, ..}}
  =
  summ {ms_location = ModLocation {ml_hi_file, ml_obj_file, ..}}
  where
setHiLocation _ summ = summ

cleanCurrentModuleTempFilesMaybe :: MonadIO m => GHC.Logger -> TmpFs -> DynFlags -> m ()
cleanCurrentModuleTempFilesMaybe logger tmpfs dflags =
  if gopt Opt_KeepTmpFiles dflags
    then liftIO $ keepCurrentModuleTempFiles logger tmpfs
    else liftIO $ cleanCurrentModuleTempFiles logger tmpfs

computeSummary ::
  Logger ->
  HscEnv ->
  FilePath ->
  IO ModSummary
computeSummary logger hsc_env src = do
    logTimedD logger ("Computing fresh ModSummary for" <+> text src) do
      summResult <- summariseFile hsc_env (ue_unsafeHomeUnit (hsc_unit_env hsc_env)) mempty src Nothing Nothing
      setHiLocation hsc_env <$> eitherMessages GhcDriverMessage summResult

-- | Read the per-module flags of fixed nodes from the persistent state, for the compile actions in this module.
readFixedNodeFlags :: Env -> IO FixedNodeFlags
readFixedNodeFlags env =
  (.make.fixedNodeFlags) <$> readMVar env.state

-- | Apply per-module GHC flags (e.g. from @per_module_plugins@) to a freshly computed summary, if there are any.
applyFixedNodeFlags :: HscEnv -> NonEmpty String -> ModSummary -> IO ModSummary
applyFixedNodeFlags hsc_env flags summary = do
  (dflags', _, _) <- GHC.parseDynamicFlags
      hsc_env.hsc_logger
      (GHC.ms_hspp_opts summary)
      (map GHC.noLoc (NonEmpty.toList flags))
  pure summary {GHC.ms_hspp_opts = dflags'}

-- | Find a module in the module graph and return its `ModSummary`.
--
-- Cheap 'ModuleNodeFixed' stubs don't carry a 'ModSummary', so one is computed on demand here. If the module had
-- per-module flags (e.g. from @per_module_plugins@) that couldn't be applied when the fixed node was created, they
-- are looked up by 'NodeKey' in the supplied map and applied now.
lookupSummary ::
  Logger ->
  FixedNodeFlags ->
  HscEnv ->
  Module ->
  IO ModSummary
lookupSummary _logger fixedNodeFlags hsc_env target =
  check =<< noteGhc notFound (mgLookupModule (hscModuleGraph hsc_env) target)
  where
    notFound =
      "Could not find ModSummary in the module graph for "
      ++
      showPprUnsafe (pprModuleFull target NotBoot)

    check = \case
      ModuleNodeCompile ms -> pure ms
      node@(ModuleNodeFixed _ OsPathModLocation {ml_hs_file_ospath}) ->
        case ml_hs_file_ospath of
          Just src -> do
            summary <- computeSummary _logger hsc_env (fromOsPath src)
            case Map.lookup (NodeKey_Module (mnKey node)) fixedNodeFlags of
              Just flags -> applyFixedNodeFlags hsc_env flags summary
              Nothing -> pure summary
          Nothing ->
            throwGhcExceptionIO (PprProgramError "Fixed node without source path" (ppr target))

-- | Obtain a `ModSummary` for the current target.
-- If the target was specified by module name, we assume that the new workflow is used, in which the module graph is
-- fully initialized in the metadata request, and look it up there.
--
-- Otherwise, the source file path is used to generate a fresh summary.
ensureSummary ::
  Logger ->
  FixedNodeFlags ->
  HscEnv ->
  TargetSpec ->
  IO ModSummary
ensureSummary logger fixedNodeFlags hsc_env = \case
  TargetModule (ModuleTarget m) -> do
    logTimedD logger ("Fetching ModSummary for" <+> ppr m <+> "from module graph") do
      lookupSummary logger fixedNodeFlags hsc_env m
  TargetModuleInterp (ModuleTarget m) -> do
    logTimedD logger ("Fetching ModSummary for" <+> ppr m <+> "from module graph") do
      lookupSummary logger fixedNodeFlags hsc_env m
  TargetSource (Target src) -> do
    computeSummary logger hsc_env (fromOsPath src)
  TargetUnit unit ->
    throwGhcExceptionIO (PprProgramError "Specified target unit for compile request" (ppr unit))
  TargetUnknown spec ->
    throwGhcExceptionIO (PprProgramError "Invalid target spec using TargetUnknown" (text spec))

-- | Compile a module with multiple home units in the session state, using the home package table to look up
-- dependencies.
--
-- First, update the current unit's configuration to include this module's dependencies.
-- Buck only provides @-package@ flags for deps that are used by a given module, while the unit state is designed to be
-- initialized up front with the deps of all modules.
-- Note: This should soon be obsolete, since we now have full control over the metadata step.
--
-- Next, perform the steps that usually happen in make mode's upsweep:
-- - Create a @ModSummary@ using @summariseFile@
-- - Call the module compilation function @compileOne@
-- - Store the resulting @HomeModInfo@ in the current unit's home package table.
--
-- Since this function is also used when evaluating an expression in a module context, we ensure that the interface's
-- @mi_top_env@ is preserved when the target is 'TargetModuleInterp', which is pruned in normal compilation mode.
compileModuleWithDepsInHpt ::
  Logger ->
  MVar WorkerState ->
  FixedNodeFlags ->
  Events ->
  TargetSpec ->
  Ghc (Maybe ModIface)
compileModuleWithDepsInHpt logger stateVar fixedNodeFlags events target =
  logTimedD logger "Compiling" do
    modifyGlobalFlags \ d -> d {ghcMode = CompManager}
    initializePlugins stateVar
    hsc_env0 <- getSession
    hmi <- liftIO $ withTaskEvents logger events target do
      summary <- ensureSummary logger fixedNodeFlags hsc_env0 target
      hsc_env1 <- withLibraryLoading stateVar (withPhaseEvents events target hsc_env0)
      -- The module's own flags may name a plugin.
      prepareLoader stateVar hsc_env1 summary.ms_hspp_opts
      ensureTopEnv hsc_env1 \ hsc_env2 -> do
        finally (compile hsc_env2 summary) (clean hsc_env2 summary)
    liftIO $ hscInsertHPT hmi hsc_env0
    pure (Just hmi.hm_iface)
  where
    compile hsc_env summary =
      compileOne (withPhaseEvents events target hsc_env) (forceRecomp summary) 1 100000 Nothing emptyHomeModInfoLinkable

    -- This bypasses another recompilation check in 'compileOne'
    forceRecomp summary =
      summary {ms_hspp_opts = gopt_set summary.ms_hspp_opts Opt_ForceRecomp}

    ensureTopEnv
      | TargetModuleInterp _ <- target = withFullTopEnv
      | otherwise = (&)

    clean HscEnv {hsc_logger, hsc_tmpfs} summary =
      cleanCurrentModuleTempFilesMaybe hsc_logger hsc_tmpfs summary.ms_hspp_opts
