-- | Running a module's @main@ via GHC's interactive evaluation.
module GhcServer.Build.Main where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Except (runExceptT)
import Data.Text (Text)
import GHC (Ghc, runTcInteractive)
import GHC.Driver.Env (hsc_home_unit, runInteractiveHsc)
import GHC.Driver.Env.Types (HscEnv (..))
import GHC.Driver.Errors.Types (hoistTcRnMessage)
import GHC.Driver.Main (ioMsgMaybe)
import GHC.Iface.Load (loadSrcInterface)
import GHC.Types.Avail (AvailInfo (..))
import GHC.Types.Name (nameOccName)
import GHC.Types.Name.Occurrence (mkVarOcc)
import GHC.Types.PkgQual (PkgQual (..))
import GHC.Unit (homeUnitId)
import GHC.Unit.Module.ModIface (mi_exports)
import GHC.Unit.Types (IsBootInterface (..), moduleName)
import GHC.Utils.Outputable (text)
import Internal.Evaluation (evaluateExpression, withTargetModule)
import Internal.Evaluation.Result (TupleMode (..))
import Internal.Log (logTimed)
import Language.Haskell.Syntax.Module.Name (ModuleName)
import System.OsPath (OsPath)
import Types.Env (Env (..))
import Types.Target (ModuleTarget (..))

-- | Check whether a module's interface exports a binding named @main@.
moduleHasMain :: HscEnv -> ModuleName -> PkgQual -> IO Bool
moduleHasMain hsc_env modname pkgqual = do
  iface <-
    runInteractiveHsc hsc_env $
    ioMsgMaybe $
    hoistTcRnMessage $
    runTcInteractive hsc_env $
    loadSrcInterface (text "checking for main") modname NotBoot pkgqual
  pure (any isMain (mi_exports iface))
  where
    isMain = \case
      Avail n -> nameOccName n == mkVarOcc "main"
      AvailTC _ _ -> False

-- | Check whether the target module's interface exports a binding named @main@.
targetHasMain :: HscEnv -> ModuleTarget -> IO Bool
targetHasMain hsc_env target =
  moduleHasMain hsc_env (moduleName target.module_) (ThisPkg (homeUnitId (hsc_home_unit hsc_env)))

-- | Check whether the target module exports @main@, without running it.
--
-- The result is @'Left' error@ if the module couldn't be resolved.
moduleExportsMain :: Env -> OsPath -> ModuleTarget -> Ghc (Either Text Bool)
moduleExportsMain env homeUnit target =
  runExceptT $ withTargetModule env homeUnit target \ hsc_env ->
    liftIO (targetHasMain hsc_env target)

-- | Interpret a module's @main@ function.
--
-- Meaning of the return values:
--
-- - @'Left' error@: Module couldn't be resolved.
-- - @'Right' 'Nothing'@: Module doesn't export @main@.
--   This is not an error, since a target can address a whole unit.
-- - @'Right' ('Just' (success, result))@: The success and return value of the evaluation.
--
-- TODO use sum type for return value
executeMain :: Env -> OsPath -> ModuleTarget -> Ghc (Either Text (Maybe (Bool, Maybe String)))
executeMain env homeUnit target =
  logTimed env.log "executeMain is called" do
    runExceptT $ withTargetModule env homeUnit target \ hsc_env ->
      liftIO (targetHasMain hsc_env target) >>= \case
        True ->
          Just <$> evaluateExpression TuplePlain target "main"
        False ->
          pure Nothing
