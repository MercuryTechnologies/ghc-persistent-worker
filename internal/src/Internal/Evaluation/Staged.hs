-- | Preparing an evaluation that an executor runs from precompiled bytecode.
--
-- The worker loads the target module and type checks the expression to build a description of what the executor should
-- run, failing if the expression is unsuitable.
module Internal.Evaluation.Staged where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE, withExceptT)
import Data.Bifunctor (bimap)
import Data.Char (isAlphaNum, isLower)
import Data.List.Extra (nubOrd)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Data.Text (Text, unpack)
import GHC (Ghc)
import GHC.Driver.DynFlags (PackageDBFlag (..), packageDBFlags)
import GHC.Driver.Env (HscEnv (..))
import GHC.Runtime.Eval (exprType, setContext)
import GHC.Tc.Module (TcRnExprMode (..))
import GHC.Unit (moduleName, moduleUnitId)
import GHC.Unit.Env (HomeUnitEnv (..), UnitEnv (..))
import GHC.Unit.Home.Graph (UnitEnvGraph (..))
import qualified GHC.Unit.Types as GHC (GenModule (..))
import GHC.Unit.Types (UnitId)
import Internal.Compat.GHC914 (moduleImport)
import Internal.Compat.PkgDb (pkgDbFilePath)
import Internal.Evaluation (qualifiedPrelude, withTargetModule)
import Internal.Evaluation.Result (mainType)
import Internal.Executors.Closure (Closure (..), resolveClosureIn)
import Internal.Executors.Env (ExecutorsEnv (..))
import Internal.Executors.Lifecycle (runInExecutor)
import Internal.Session (withGhcMakeModule)
import Internal.State (stateHooksNoop)
import Prelude hiding (log)
import System.OsPath.Extra (OsPath, toOsPath)
import Types.Api (ExecutorId (..), HomeModule (..), RequestId, fromGhcModuleName, fromUnitId)
import Types.Args (Args (..))
import Types.BuckArgs (IsInterpreted (..))
import Types.Env (Env (..))
import Types.Evaluation.Args (EvaluationArgs (..))
import Types.Evaluation.Deps (EvaluationDep (..))
import Types.Evaluation.Gbc (
  EvaluationMain (..),
  EvaluationTarget (..),
  GbcEvaluation (..),
  GbcModule (..),
  MainType (..),
  )
import Types.Executor.Protocol (EvaluationResult (..), ExecutorTask (..), ExecutorsError (..))
import Types.Target (ModuleTarget (..))

-- | Compat for 9.14.
unitEnv_assocs :: UnitEnvGraph a -> [(UnitId, a)]
unitEnv_assocs (UnitEnvGraph x) = Map.assocs x

-- | Whether the expression is an unqualified variable name, the only form executors can run.
isIdentifier :: Text -> Bool
isIdentifier =
  fromMaybe False .
  fmap check .
  Text.uncons
  where
    check (h, t) = idStartChar h && Text.all idChar t

    idStartChar c = isLower c || c == '_'

    idChar c = isAlphaNum c || c `elem` ("_'" :: String)

-- | The distinct package databases of all home units.
homePackageDbs :: HscEnv -> [FilePath]
homePackageDbs hsc_env =
  nubOrd [
    path |
    (_, env) <- unitEnv_assocs hsc_env.hsc_unit_env.ue_home_unit_graph,
    PackageDB ref <- packageDBFlags env.homeUnitEnv_dflags,
    Just path <- [pkgDbFilePath ref]
  ]

-- | Type check the expression in the context of the target module.
-- Returns how the executor should run it and the package databases it needs.
sessionResources ::
  Env ->
  OsPath ->
  ModuleTarget ->
  Text ->
  ExceptT Text Ghc (MainType, [FilePath])
sessionResources env homeUnit target expression =
  withTargetModule env homeUnit target \ hsc_env -> do
    ty <- lift do
      setContext [moduleImport target.module_, qualifiedPrelude]
      exprType TM_Inst (unpack expression)
    main <- except (mainType ty)
    pure (main, homePackageDbs hsc_env)

-- | Load the target module in the worker and analyze the expression.
-- Fails if the module doesn't load or the expression is unsupported.
analyzeInSession :: Env -> EvaluationArgs -> OsPath -> ExceptT Text IO (MainType, [FilePath])
analyzeInSession env task homeUnit =
  ExceptT $ fromMaybe loadFailed <$> withGhcMakeModule stateHooksNoop Interpreted task.target env \ _ ->
    Just <$> runExceptT (sessionResources env homeUnit task.target task.expression)
  where
    loadFailed = Left "Loading the target module failed"

validateArgs :: EvaluationArgs -> Maybe OsPath -> ExceptT Text IO OsPath
validateArgs task = \case
  Just homeUnit | isIdentifier task.expression -> pure homeUnit
  Just _ -> throwE "the expression is not an identifier"
  Nothing -> throwE "no home unit"

-- | Describe what the executor should run, or fail with the reason why that isn't possible.
stagedTarget :: Env -> EvaluationArgs -> ExceptT Text IO EvaluationTarget
stagedTarget env task = do
  homeUnit <- validateArgs task env.args.homeUnit
  target <$> analyzeInSession env task homeUnit
  where
    target (type_, packageDbs) =
      EvaluationTarget {
        packageDbs = toOsPath <$> packageDbs,
        env = bimap Text.pack Text.pack <$> env.args.evalEnv,
        main = EvaluationMain {
          unit = fromUnitId (moduleUnitId task.target.module_),
          module_ = fromGhcModuleName (moduleName task.target.module_),
          name = task.expression,
          type_
        }
      }

-- | The wire description of a closure module.
gbcModule :: EvaluationDep -> GbcModule
gbcModule dep =
  GbcModule {
    home = homeUnitModule dep.home,
    hash = Text.pack (show dep.hash),
    deps = homeUnitModule <$> dep.deps,
    payload = dep.bytecode
  }
  where
    homeUnitModule (GHC.Module unit name) =
      HomeModule {unit = fromUnitId unit, name = fromGhcModuleName name}

-- | The request for the executor, carrying the complete closure.
gbcEvaluation :: EvaluationTarget -> Closure -> GbcEvaluation
gbcEvaluation target closure =
  GbcEvaluation {
    target,
    units = fromUnitId <$> closure.units,
    modules = gbcModule <$> closure.modules,
    extraLibs = closure.extraLibs
  }

runGbcInExecutor ::
  Env ->
  ExecutorsEnv ->
  ExecutorId ->
  RequestId ->
  EvaluationArgs ->
  ExceptT ExecutorsError IO EvaluationResult
runGbcInExecutor env executorsEnv executorId requestId task = do
  target <- withExceptT StagedGbcFailed (stagedTarget env task)
  closure <- liftGbcFailed (resolveClosureIn executorsEnv target.main)
  ExceptT (runInExecutor executorsEnv executorId requestId (EvaluateGbc (gbcEvaluation target closure)))
  where
    liftGbcFailed = withExceptT StagedGbcFailed . ExceptT
