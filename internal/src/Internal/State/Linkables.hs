{-# LANGUAGE CPP #-}

module Internal.State.Linkables where

import Control.Concurrent (MVar)
import GHC.Driver.Env.Types (HscEnv)
import Types.Log (Logger (..))
import Types.State (WorkerState)

#if defined(LINKABLES)

import Control.Applicative ((<|>))
import Control.Concurrent (getNumCapabilities, modifyMVar, modifyMVar_, readMVar)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Maybe (MaybeT (..))
import Data.Foldable (for_)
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
import GHC.Unit.Finder.Types (InstalledFindResult (..))
import GHC.Unit.Home.Graph (HomeUnitEnv (..), unitEnv_lookup_maybe)
import GHC.Unit.Home.ModInfo (HomeModInfo (..), HomeModLinkable (..))
import GHC.Unit.Home.PackageTable (addHomeModInfoToHpt, lookupHptByModule)
import GHC.Unit.Module.Location (ModLocation)
import GHC.Unit.Module.ModIface (mi_module)
import GHC.Unit.Types (toUnitId)
import GHC.Utils.Outputable (parens, ppr, (<+>))
import Internal.AbiHash (ifaceModHash)
import Internal.Cache.Bytecode (touchBcoCache)
import Internal.Cache.Hpt (loadCachedByteCodeFrom, reloadIfaceFromDisk)
import Internal.Compat.Gbc (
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
import Types.FeatureFlags (Feature (FeatureConcurrentLazyByteCode, FeatureGbc))
import Types.Settings (featureOn, whenFeature)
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
-- Loading and compiling happen outside the state's lock: they can take long, and every
-- compile task needs the state meanwhile. Only the insert takes the lock. It looks the module
-- up in the HPT once more and adds the bytecode only to the same interface, and only if that
-- entry has no bytecode yet, so it never replaces a module compiled meanwhile.
lazyLoadByteCode ::
  Logger ->
  MVar WorkerState ->
  HscEnv ->
  HomeModInfo ->
  IO (Maybe HomeByteCode)
lazyLoadByteCode logger stateVar hsc_env hmi = do
  logger.debugD ("Loading lazy bytecode for " <+> ppr module_)
  state0 <- readMVar stateVar
  runMaybeT (load state0) >>= traverse \ bytecode ->
    modifyMVar stateVar \ state -> insertBytecode state bytecode
  where
    load state = do
      location <- liftIO $ findLocation state.make.hug
      MaybeT (fromFile state location) <|> fromCore location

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
      let unit = moduleUnitId module_
      for_ (unitEnv_lookup_maybe unit state.make.hug) \ hue ->
        insertIntoHpt bytecode (homeUnitEnv_hpt hue)
      pure (state, bytecode)

    insertIntoHpt bytecode hpt =
      lookupHptByModule hpt module_ >>= \case
        Just current
          | sameIface current
          , Nothing <- current.hm_linkable.homeMod_bytecode
          -> addHomeModInfoToHpt (withByteCode bytecode current) hpt
          | otherwise
          -> pure ()
        Nothing -> addHomeModInfoToHpt (withByteCode bytecode hmi) hpt

    sameIface current = ifaceModHash current.hm_iface == ifaceModHash hmi.hm_iface

    withByteCode bytecode entry =
      entry {hm_linkable = entry.hm_linkable {homeMod_bytecode = Just bytecode}}

    module_ = mi_module hmi.hm_iface

-- | If the link target is a home module that's missing bytecode (because it was restored from cache), load it from the
-- interface into the HPT and store it in the returned value.
-- 'selectLinkDeps' will then choose the bytecode for linking.
-- If the interface does not contain Core bindings, this will not have an effect.
addLazyByteCode ::
  Logger ->
  MVar WorkerState ->
  HscEnv ->
  HomeModInfo ->
  IO HomeModInfo
addLazyByteCode logger stateVar hsc_env = \case
  hmi@HomeModInfo {hm_linkable = HomeModLinkable {homeMod_bytecode = Nothing}} -> do
    homeMod_bytecode <- lazyLoadByteCode logger stateVar hsc_env hmi
    pure hmi {hm_linkable = hmi.hm_linkable {homeMod_bytecode}}
  hmi -> pure hmi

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
--
-- With 'FeatureConcurrentLazyByteCode', the modules load on as many threads as there are
-- capabilities. This runs under the loader lock, so every other splice waits for it.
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
  state <- readMVar stateVar
  threads <-
    if featureOn FeatureConcurrentLazyByteCode state.settings
    then getNumCapabilities
    else pure 1
  (resolved, homeMods) <-
    resolveHomeLinkDeps threads (addLazyByteCode logger stateVar hsc_env) hsc_env opts pls srcSpan mods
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
