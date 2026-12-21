{-# LANGUAGE CPP #-}

module Internal.State.Linkables where

import Control.Concurrent (MVar)
import GHC.Driver.Env.Types (HscEnv)
import Types.Log (Logger (..))
import Types.State (WorkerState)

#if defined(LINKABLES)

import Control.Applicative ((<|>))
import Control.Concurrent (modifyMVar, modifyMVar_, readMVar)
import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.Foldable (traverse_)
import Data.Maybe (isNothing)
import GHC (Module)
import GHC.Driver.Env (hscInterp)
import GHC.Driver.Env.Types (HscEnv (..))
import GHC.Linker.Deps (LinkDepsOpts, selectLinkDeps)
import GHC.Linker.Loader (initLinkDepsOpts)
import qualified GHC.Linker.Types
import GHC.Linker.Types (LinkDeps, Linkables (Linkables), LoaderState)
import GHC.Runtime.Interpreter (Interp)
import GHC.Types.SrcLoc (SrcSpan)
import GHC.Unit (moduleUnitId)
import GHC.Unit.Env (UnitEnv (..))
import GHC.Unit.Finder.Types (InstalledFindResult (..))
import GHC.Unit.Home.Graph (HomeUnitEnv (..), unitEnv_lookup_maybe)
import GHC.Unit.Home.ModInfo (HomeModInfo (..), HomeModLinkable (..))
import GHC.Unit.Home.PackageTable (addHomeModInfoToHpt)
import GHC.Unit.Module.Location (ModLocation, ml_hi_file)
import GHC.Unit.Module.ModIface (mi_module)
import GHC.Unit.Types (toUnitId)
import GHC.Utils.Outputable (empty, parens, ppr, text, vcat, (<+>))
import Internal.Cache.Bytecode (touchBcoCache)
import Internal.Cache.Hpt (loadCachedByteCodeFrom, reloadIfaceFromDisk)
import Internal.Compat.Gbc (
  bytecodeFile,
  loadByteCodeFile,
  )
import Internal.Compat.Gbc.Linkables (
  ResolvedLinkDeps,
  findExactModuleIn,
  linkDepsBcoUsage,
  resolveHomeLinkDeps,
  )
import Internal.Error (workerErrorIO)
import Internal.State.ExtraLibs (loadUnitLibraries)
import Types.Compat.Gbc (HomeByteCode)
import Types.FeatureFlags (Feature (FeatureGbc))
import Types.Settings (whenFeature)
import Types.State (WorkerState (..))
import Types.State.Make (MakeState (..))

-- | An absent 'ModLocation' should be fatal even if we don't end up loading bytecode, since we always add it to the
-- Finder when restoring from cache.
requireLocation ::
  HscEnv ->
  Module ->
  InstalledFindResult ->
  IO ModLocation
requireLocation hsc_env module_ = \case
  InstalledFound location -> pure location
  InstalledNoPackage {} -> emitError "no package"
  InstalledNotFound {} -> emitError "not found"
  where
    emitError msg =
      workerErrorIO hsc_env ("Lazy bytecode loader could not find location of" <+> ppr module_ <+> parens msg)

-- | Load bytecode from an interface given an HPT entry.
--
-- Query the Finder for a 'ModLocation', since we don't have a file path available, which is normally used when loading
-- bytecode from cache upfront.
-- Then, compile bytecode from Core as usual.
-- If the in-memory interface has no Core, reload the interface from disk.
-- If that still yields no Core, skip and return 'Nothing'.
-- Otherwise, add the bytecode to the HPT in the state and return it.
-- HPTs are stored in 'IORef's, so the bytecode will be available to other compile tasks immediately.
--
-- TODO possible race: when two splices are linked concurrently, and both enter @addLazyByteCode@ with @Nothing@, we'll
-- probably compile bytecode twice.
-- Maybe just look it up in the HUG inside of @modifyMVar@ once more.
lazyLoadByteCode ::
  Logger ->
  MVar WorkerState ->
  HscEnv ->
  HomeModInfo ->
  IO (Maybe HomeByteCode)
lazyLoadByteCode logger stateVar hsc_env hmi = do
  logger.debugD ("Loading lazy bytecode for " <+> ppr module_)
  modifyMVar stateVar \ state ->
    maybe (state, Nothing) (fmap Just) <$> runMaybeT (withState state)
  where
    withState state = do
      location <- liftIO $ findLocation state.make.hug
      bytecode <- MaybeT (fromFile state location) <|> fromCore location
      liftIO $ insertBytecode state bytecode

    fromFile state location =
      whenFeature FeatureGbc state.settings do
        loadByteCodeFile hsc_env location module_

    fromCore location =
      MaybeT (fromIface location (hm_iface hmi))
      <|>
      -- The in-memory interface may be missing Core bindings even though the on-disk interface has them, so reload
      -- it from disk and try once more before giving up.
      MaybeT (fromIface location =<< reloadIfaceFromDisk hsc_env location)

    fromIface location iface =
      loadCachedByteCodeFrom hsc_env location iface (hm_details hmi)

    findLocation hug = do
      result <- findExactModuleIn hsc_env hug (toUnitId <$> module_)
      requireLocation hsc_env module_ result

    insertBytecode state bytecode = do
      let hm_iface = hmi.hm_iface
          new = hmi {hm_iface, hm_linkable = hmi.hm_linkable {homeMod_bytecode = Just bytecode}}
          unit = moduleUnitId (mi_module hm_iface)
      traverse_ (insertIntoHpt new) (unitEnv_lookup_maybe unit state.make.hug)
      -- The linker looks the module up in the session's home unit graph. The
      -- HPT of the module's unit there is not the state's when another session
      -- replaced the unit in the state after this one was restored, e.g. a
      -- metadata step of that unit running next to this compile.
      traverse_ (insertIntoHpt new)
        (unitEnv_lookup_maybe unit hsc_env.hsc_unit_env.ue_home_unit_graph)
      pure (state, bytecode)

    insertIntoHpt new hue = addHomeModInfoToHpt new (homeUnitEnv_hpt hue)

    module_ = mi_module hmi.hm_iface

-- | If the link target is a home module that's missing bytecode (because it was restored from cache), load it from the
-- interface into the HPT and store it in the returned value.
-- 'selectLinkDeps' will then choose the bytecode for linking.
--
-- A module that is left with neither bytecode nor an object linkable cannot be linked.
-- GHC's linker would panic on it, so this fails first, with an error that names the
-- module and the files that were consulted.
addLazyByteCode ::
  Logger ->
  MVar WorkerState ->
  HscEnv ->
  HomeModInfo ->
  IO HomeModInfo
addLazyByteCode logger stateVar hsc_env = \case
  hmi@HomeModInfo {hm_linkable = HomeModLinkable {homeMod_bytecode = Nothing}} -> do
    homeMod_bytecode <- lazyLoadByteCode logger stateVar hsc_env hmi
    when (isNothing homeMod_bytecode && isNothing hmi.hm_linkable.homeMod_object) do
      missingLinkable stateVar hsc_env (mi_module hmi.hm_iface)
    pure hmi {hm_linkable = hmi.hm_linkable {homeMod_bytecode}}
  hmi -> pure hmi

-- | Fail a link that needs a home module for which the worker has no code.
--
-- This is the case when the module was restored from a cache that has its interface
-- without Core bindings and lacks its bytecode file.
missingLinkable :: MVar WorkerState -> HscEnv -> Module -> IO a
missingLinkable stateVar hsc_env module_ = do
  state <- readMVar stateVar
  result <- findExactModuleIn hsc_env state.make.hug (toUnitId <$> module_)
  location <- requireLocation hsc_env module_ result
  workerErrorIO hsc_env $ vcat [
    "Cannot link" <+> ppr module_ <+> "because the worker has neither bytecode nor object code for it.",
    maybe empty (\ file -> "Its bytecode file" <+> text file <+> "could not be loaded.")
      (bytecodeFile location),
    "Its interface" <+> text (ml_hi_file location) <+> "has no Core bindings."
    ]

-- | Load the extra libraries of the units of the given modules.
--
-- This is needed when a splice needs those modules linked.
-- In a compile, 'Internal.State.ExtraLibs.withLibraryLoading' has loaded
-- them already, before GHC evaluated any code.
-- This is a second guard on the link itself, for a link that does not go through
-- that hook, such as evaluating bytecode in a module's context (e.g. for testing).
ensureLibraries :: MVar WorkerState -> HscEnv -> Interp -> [HomeModInfo] -> IO ()
ensureLibraries stateVar hsc_env interp homeMods =
  loadUnitLibraries stateVar hsc_env interp unitIds
  where
    unitIds = [moduleUnitId (mi_module hm_iface) | HomeModInfo {hm_iface} <- homeMods]

-- | Wrap the native 'resolveLinkDeps' to lazily load bytecode for all home modules that lack it.
linkablesResolve ::
  Logger ->
  MVar WorkerState ->
  HscEnv ->
  LinkDepsOpts ->
  LoaderState ->
  SrcSpan ->
  [Module] ->
  IO ResolvedLinkDeps
linkablesResolve logger stateVar hsc_env opts pls srcSpan mods = do
  (resolved, homeMods) <- resolveHomeLinkDeps (addLazyByteCode logger stateVar hsc_env) hsc_env opts pls srcSpan mods
  ensureLibraries stateVar hsc_env (hscInterp hsc_env) homeMods
  pure resolved

-- | Wrap the native 'selectLinkDeps' to update the BCO tracking metadata.
linkablesSelect ::
  MVar WorkerState ->
  LinkDepsOpts ->
  Interp ->
  SrcSpan ->
  ResolvedLinkDeps ->
  IO LinkDeps
linkablesSelect stateVar opts interp srcSpan resolved = do
  deps <- selectLinkDeps opts interp srcSpan resolved
  modifyMVar_ stateVar \ state ->
    pure state {make = touchBcoCache (linkDepsBcoUsage deps) state.make}
  pure deps

newLinkables ::
  Logger ->
  MVar WorkerState ->
  HscEnv ->
  LoaderState ->
  IO Linkables
newLinkables logger stateVar hsc_env pls = do
  pure Linkables {
    linkablesResolve = linkablesResolve logger stateVar hsc_env (initLinkDepsOpts hsc_env) pls,
    linkablesSelect = linkablesSelect stateVar (initLinkDepsOpts hsc_env) (hscInterp hsc_env)
  }

#endif

installLinkables :: Logger -> MVar WorkerState -> HscEnv -> HscEnv

#if defined(LINKABLES)

installLinkables logger stateVar hsc_env =
  hsc_env {hsc_linkables = newLinkables logger stateVar}

#else

installLinkables _ _ = id

#endif
