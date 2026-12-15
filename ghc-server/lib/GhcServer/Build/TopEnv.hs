{-# LANGUAGE CPP #-}

-- | Restoring the top-level environment of a loaded module without recompiling it.
--
-- The interpreter needs the exports and imports of a module to resolve its names.
-- A plugin captures them while the module is typechecked, and they are then stored in the module's interface.
module GhcServer.Build.TopEnv where

import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import qualified GHC
import GHC (ModIface, ModSummary (..))
import GHC.Driver.Env (HscEnv (..), hscInsertHPT, hscSetFlags, hsc_HPT)
import GHC.Driver.Main (hscParse, hscTypecheckRename)
import GHC.Driver.Plugins (
  Plugin (..),
  PluginWithArgs (..),
  Plugins (..),
  StaticPlugin (..),
  defaultPlugin,
  )
import GHC.Iface.Syntax (IfaceImport (..), ImpIfaceList (..))
import GHC.Tc.Types (ImpUserList (..), ImportUserSpec (..), TcGblEnv (..))
import GHC.Types.Name.Reader (GlobalRdrEnv, forceGlobalRdrEnv, globalRdrEnvLocal)
import GHC.Unit.Home.ModInfo (HomeModInfo (..))
import GHC.Unit.Home.PackageTable (lookupHpt)
import GHC.Unit.Module.ModIface (IfaceTopEnv (..), set_mi_top_env)
import Types.Target (ModuleTarget (..), TargetSpec (..))

#if MIN_VERSION_GLASGOW_HASKELL(9,14,0,0)
import GHC.Types.Avail (sortAvails)
import GHC.Types.Name.Reader (globalRdrEnvElts, gresToAvailInfo)
import GHC.Types.Name.Set (nameSetElemsStable)
#endif

-- | The parts of a typechecked module that determine its top-level environment.
data CapturedTopEnv =
  CapturedTopEnv {
    rdrEnv :: GlobalRdrEnv,
    importDecls :: [ImportUserSpec]
  }

-- | A plugin that stores the top-level environment of the typechecked module in a reference.
captureTopEnvPlugin :: IORef (Maybe CapturedTopEnv) -> Plugin
captureTopEnvPlugin ref =
  defaultPlugin {
    typeCheckResultAction = \ _ _ tc_gbl ->
      liftIO $ atomicModifyIORef' ref \ _old ->
        (Just CapturedTopEnv {rdrEnv = tc_gbl.tcg_rdr_env, importDecls = tc_gbl.tcg_import_decls}, tc_gbl)
  }

-- | Install the capturing plugin in a session and return the reference that receives the environment.
withCaptureTopEnv :: HscEnv -> IO (HscEnv, IORef (Maybe CapturedTopEnv))
withCaptureTopEnv hsc_env = do
  ref <- newIORef Nothing
  pure (hsc_env {hsc_plugins = plugins {staticPlugins = plugin ref : staticPlugins plugins}}, ref)
  where
    plugins = hsc_env.hsc_plugins

    plugin ref = mkStaticPlugin (PluginWithArgs (captureTopEnvPlugin ref) [])

-- | Store a captured environment in an interface.
patchTopEnv :: CapturedTopEnv -> ModIface -> ModIface
patchTopEnv CapturedTopEnv {rdrEnv, importDecls} =
  set_mi_top_env (ifaceTopEnv rdrEnv (mkIfaceImports importDecls))

-- | Give an already loaded module a complete top-level environment.
--
-- The module is parsed and typechecked, but not compiled, and the captured environment replaces the one in its
-- interface.
-- Existing bytecode and object code stay untouched.
-- An environment that is already present is always replaced, since a synthesized one lacks imports.
--
-- Returns 'Nothing' if the target is not a module or has not been loaded.
ensureTopEnv :: HscEnv -> TargetSpec -> IO ModSummary -> IO (Maybe ModIface)
ensureTopEnv hsc_env target fetchSummary =
  case target of
    TargetModule (ModuleTarget m) -> go (GHC.moduleName m)
    TargetModuleInterp (ModuleTarget m) -> go (GHC.moduleName m)
    _ -> pure Nothing
  where
    go modName = do
      existing <- lookupHpt (hsc_HPT hsc_env) modName
      case existing of
        Nothing -> pure Nothing
        Just hmi -> Just <$> refresh hmi

    refresh hmi = do
      summary <- fetchSummary
      (hsc_env0, ref) <- withCaptureTopEnv hsc_env
      let hsc_env' = hscSetFlags summary.ms_hspp_opts hsc_env0
      hpm <- hscParse hsc_env' summary
      _ <- hscTypecheckRename hsc_env' summary hpm
      captured <- readIORef ref
      let iface' = maybe hmi.hm_iface (\ env -> patchTopEnv env hmi.hm_iface) captured
      hscInsertHPT hmi {hm_iface = iface'} hsc_env
      pure iface'

#if MIN_VERSION_GLASGOW_HASKELL(9,14,0,0)

-- | Convert import declarations to their interface representation.
mkIfaceImports :: [ImportUserSpec] -> [IfaceImport]
mkIfaceImports = map \case
  ImpUserSpec decl ImpUserAll -> IfaceImport decl ImpIfaceAll
  ImpUserSpec decl (ImpUserExplicit env parents) ->
    IfaceImport decl (ImpIfaceExplicit (sortAvails env) (nameSetElemsStable parents))
  ImpUserSpec decl (ImpUserEverythingBut ns) -> IfaceImport decl (ImpIfaceEverythingBut (nameSetElemsStable ns))

ifaceTopEnv :: GlobalRdrEnv -> [IfaceImport] -> IfaceTopEnv
ifaceTopEnv rdrEnv imports =
  IfaceTopEnv (sortAvails (gresToAvailInfo (globalRdrEnvElts exports))) imports
  where
    exports = forceGlobalRdrEnv (globalRdrEnvLocal rdrEnv)

-- | A static plugin that needs no initialisation by the plugin loader.
mkStaticPlugin :: PluginWithArgs -> StaticPlugin
mkStaticPlugin plugin = StaticPlugin plugin True

#else

-- | Convert import declarations to their interface representation.
mkIfaceImports :: [ImportUserSpec] -> [IfaceImport]
mkIfaceImports = map \case
  ImpUserSpec decl ImpUserAll -> IfaceImport decl ImpIfaceAll
  ImpUserSpec decl (ImpUserExplicit env) -> IfaceImport decl (ImpIfaceExplicit (forceGlobalRdrEnv env))
  ImpUserSpec decl (ImpUserEverythingBut ns) -> IfaceImport decl (ImpIfaceEverythingBut ns)

ifaceTopEnv :: GlobalRdrEnv -> [IfaceImport] -> Maybe IfaceTopEnv
ifaceTopEnv rdrEnv imports = Just (IfaceTopEnv (forceGlobalRdrEnv (globalRdrEnvLocal rdrEnv)) imports)

-- | A static plugin that needs no initialisation by the plugin loader.
mkStaticPlugin :: PluginWithArgs -> StaticPlugin
mkStaticPlugin = StaticPlugin

#endif
