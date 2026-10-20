-- | Compiler plugin for computing @mi_top_env@ for an interface without having to run the compilation pipeline again in
-- interpreter mode.
-- Without @mi_top_env@, which comprises a module's exports and imports, we cannot run the interpreter.
module Internal.Compile.TopEnv where

import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import GHC (ModIface)
import GHC.Driver.Env (HscEnv (..))
import GHC.Driver.Plugins (Plugin (..), PluginWithArgs (..), Plugins (..), defaultPlugin)
import GHC.Tc.Types (ImportUserSpec, TcGblEnv (..))
import GHC.Types.Name.Reader (GlobalRdrEnv)
import GHC.Unit.Home.ModInfo (HomeModInfo (..))
import GHC.Unit.Module.ModIface (set_mi_top_env)
import Internal.Compat.GHC914 (ifaceTopEnv, mkIfaceImports, mkStaticPlugin)

-- | The data captured from a module's 'TcGblEnv' that is sufficient to reconstruct its top-level environment.
data CapturedTopEnv =
  CapturedTopEnv {
    rdrEnv :: GlobalRdrEnv,
    importDecls :: [ImportUserSpec]
  }

-- | A 'Plugin' that stores a module's 'GlobalRdrEnv' and import declarations in the given 'IORef' as soon as
-- typechecking completes.
captureTopEnvPlugin :: IORef (Maybe CapturedTopEnv) -> Plugin
captureTopEnvPlugin ref =
  defaultPlugin {
    typeCheckResultAction = \ _ _ tc_gbl ->
      liftIO $ atomicModifyIORef' ref \ _old ->
        (Just CapturedTopEnv {rdrEnv = tc_gbl.tcg_rdr_env, importDecls = tc_gbl.tcg_import_decls}, tc_gbl)
  }

-- | Add the top env plugin to the session's static plugins and return an 'IORef' that exfiltrates the env.
withCaptureTopEnv :: HscEnv -> IO (HscEnv, IORef (Maybe CapturedTopEnv))
withCaptureTopEnv hsc_env = do
  ref <- newIORef Nothing
  pure (hsc_env {hsc_plugins = plugins {staticPlugins = plugin ref : staticPlugins plugins}}, ref)
  where
    plugins = hsc_env.hsc_plugins

    plugin ref = mkStaticPlugin (PluginWithArgs (captureTopEnvPlugin ref) [])

-- | Set @mi_top_env@ on a 'ModIface' from a captured env.
patchTopEnv :: CapturedTopEnv -> ModIface -> ModIface
patchTopEnv CapturedTopEnv {rdrEnv, importDecls} =
  set_mi_top_env (ifaceTopEnv rdrEnv (mkIfaceImports importDecls))

-- | Run an action with an 'HscEnv' that includes a plugin for capturing a module's environment.
-- This should be used when typechecking a single module, since the plugin just overwrites its state whenever the
-- typechecker is run.
withFullTopEnv :: HscEnv -> (HscEnv -> IO HomeModInfo) -> IO HomeModInfo
withFullTopEnv hsc_env0 use = do
  (hsc_env1, ref) <- withCaptureTopEnv hsc_env0
  result <- use hsc_env1
  captured <- readIORef ref
  pure (maybe id patch captured result)
  where
    patch env hmi = hmi {hm_iface = patchTopEnv env hmi.hm_iface}
