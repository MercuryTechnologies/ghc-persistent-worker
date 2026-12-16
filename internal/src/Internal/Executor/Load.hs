{-# LANGUAGE CPP #-}

-- | Loading and running precompiled bytecode inside an executor.
--
-- A request carries the complete closure of its entry point as paths and hashes of bytecode files.
-- The executor compares it with what it has loaded and reads and loads only the modules that are missing or outdated.
--
-- The executor creates a single GHC session at startup and keeps it until it exits.
-- The session doesn't read interface files.
-- Each request gets its own home unit with the package databases of the evaluation, as a copy of the session
-- environment that shares the interpreter.
--
-- All mutable state lives in one shared variable, which also acts as the lock for loading.
module Internal.Executor.Load where

import Control.Concurrent.MVar (modifyMVar)
import Control.Exception (SomeException, finally, try)
import Control.Monad (unless, void)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE, withExceptT)
import Data.Foldable (for_)
import Data.Functor ((<&>))
import Data.List.NonEmpty (nonEmpty)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import Data.Text (Text, unpack)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Tuple.Extra (fst3)
import GHC (ForeignHValue)
import GHC.Builtin.Names (gHC_INTERNAL_GHCI_HELPERS)
import GHC.Driver.Env (HscEnv (..), hscInterp)
import GHC.Iface.Env (lookupNameCache)
import GHC.Linker.Loader (loadName)
import GHC.Linker.Types (LinkDeps (..), Linkable, Linkables (..))
import GHC.Runtime.Interpreter (evalIO, evalString)
import GHC.Types.Name.Occurrence (mkVarOcc)
import GHC.Types.Unique.DSet (emptyUniqDSet)
import GHC.Unit.Types (Definite (..), GenUnit (RealUnit), Module, UnitId, mkModule)
import Internal.Cache.Bytecode (unloadModules)
import Internal.Compat.Gbc (support_Gbc)
import Internal.Executor.LoaderUpdate (LoaderUpdate (..), evictLoaded, loaderUpdate, updateLoaded)
import Internal.Executor.Output (Attach, withAttached)
import Internal.Executor.Session (Executor, ExecutorState (..), attempt, withTemporaryHomeUnit)
import Internal.State.ExtraLibs (loadLibrary)
import System.Environment (setEnv)
import System.OsPath.Extra (fromOsPath)
import Types.Api (HomeModule, homeModuleToGhc, toGhcModuleName, toUnitId)
import Types.Evaluation.Deps (ExtraLib (..))
import Types.Evaluation.Gbc (
  EvaluationMain (..),
  EvaluationTarget (..),
  GbcEvaluation (..),
  GbcModule (..),
  MainType (..),
  )
import Types.Evaluation.Report (EvalReport (..), EvalStatus (..), evalAborted, evalReport)
import Types.Executor.Protocol (ExecutorError (..))

#if defined(GBC)

import GHC.ByteCode.Serialize (readBinByteCode)
import GHC.Linker.Types (mkLinkableUsage, mkModuleByteCodeLinkable)

#else

import Data.Time (UTCTime)

readBinByteCode :: HscEnv -> String -> IO a
readBinByteCode = error "GBC not supported"

mkModuleByteCodeLinkable :: UTCTime -> a -> Linkable
mkModuleByteCodeLinkable = error "GBC not supported"

mkLinkableUsage :: Linkable -> Linkable
mkLinkableUsage = id

#endif

-- | Load the requested native libraries that aren't loaded yet.
loadExtraLibs :: HscEnv -> Set ExtraLib -> [ExtraLib] -> IO (Set ExtraLib)
loadExtraLibs env loaded requested = do
  for_ new \ lib -> loadLibrary env (hscInterp env) (fromOsPath <$> lib.paths) (unpack lib.name)
  pure (loaded <> new)
  where
    new = Set.fromList requested Set.\\ loaded

-- | Provide the linker with the exact modules and packages to load, bypassing its interface file based discovery.
stagedLinkables :: [Linkable] -> [UnitId] -> Linkables
stagedLinkables linkables units =
  Linkables {
    linkablesResolve = \ _ _ -> pure (),
    linkablesSelect = \ _ () -> pure LinkDeps {
      ldNeededLinkables = linkables,
      ldAllLinkables = mkLinkableUsage <$> linkables,
      ldUnits = units,
      ldNeededUnits = emptyUniqDSet
    }
  }

-- | Read the bytecode files of the modules to load.
-- The timestamp is the executor's generation, so that a reload module supersedes its older version.
decodePayloads :: HscEnv -> Int -> [GbcModule] -> IO [Linkable]
decodePayloads env generation =
  traverse (fmap (mkModuleByteCodeLinkable time) . readBinByteCode env . fromOsPath . (.payload))
  where
    time = posixSecondsToUTCTime (fromIntegral generation)

-- | The module containing the entry point.
entryModule :: EvaluationMain -> Module
entryModule main =
  mkModule (RealUnit (Definite (toUnitId main.unit))) (toGhcModuleName main.module_)

-- | Load a top-level variable from a module known to the session.
loadVar :: HscEnv -> Module -> String -> IO ForeignHValue
loadVar env mod' occ = do
  name <- lookupNameCache env.hsc_NC mod' (mkVarOcc occ)
  fst3 <$> loadName (hscInterp env) env name

-- | Link what the request needs and look up its entry point.
-- Returns the updated state and the environment that can see the modules, together with the entry
-- point.
loadClosure :: GbcEvaluation -> ExecutorState -> IO (ExecutorState, (HscEnv, ForeignHValue))
loadClosure request state = do
  env0 <- withTemporaryHomeUnit state.env request.target.packageDbs
  libs <- loadExtraLibs env0 state.libs request.extraLibs
  linkables <- decodePayloads env0 generation plan.outdated
  let env = env0 {hsc_linkables = \ _ _ -> pure (stagedLinkables linkables (toUnitId <$> request.units))}
  entry <- loadVar env (entryModule request.target.main) (unpack request.target.main.name)
  pure (state {loaded = updateLoaded plan state.loaded, libs, generation}, (env, entry))
  where
    plan = loaderUpdate state.loaded request.modules

    generation = state.generation + 1

-- | Load the modules of a request exclusively.
--
-- After a failure, the dependencies may have been partially loaded, so the record of loaded modules
-- is cleared, which makes the next request load everything it needs again.
loadExclusively :: Executor -> GbcEvaluation -> IO (Either Text (HscEnv, ForeignHValue))
loadExclusively var request =
  modifyMVar var \ state ->
    attempt (loadClosure request state) <&> \case
      Right (state', result) -> (state', Right result)
      Left err -> (state {loaded = [], generation = state.generation + 1}, Left err)

-- | Unload the bytecode of the given modules that are loaded and remove them and their dependents from the record,
-- so that later requests load them again.
-- After a failure, the loader state is uncertain, so the record is cleared like after a failed load.
evictModules :: Executor -> [HomeModule] -> IO (Either Text ())
evictModules var homes =
  modifyMVar var \ state ->
    attempt (evict state) <&> \case
      Right state' -> (state', Right ())
      Left err -> (state {loaded = [], generation = state.generation + 1}, Left err)
  where
    evict state = do
      for_ (nonEmpty (homeModuleToGhc <$> filter (`Map.member` state.loaded) homes)) (unload state.env)
      pure state {loaded = evictLoaded homes state.loaded}

    unload env = unloadModules (hscInterp env)

-- | Set the requested environment variables and run the entry point.
-- A failure of the entry point is reported as the result.
runMain :: HscEnv -> EvaluationTarget -> ForeignHValue -> IO EvalReport
runMain env target entry = do
  for_ target.env \ (name, value) -> setEnv (unpack name) (unpack value)
  either evalAborted id <$> attempt case target.main.type_ of
    MainIO -> succeeded Nothing <$ evalIO interp entry
    MainString -> succeeded . Just <$> evalString interp entry
  where
    succeeded result = (evalReport (EvalFinished True)) {result}

    interp = hscInterp env

-- | Flush the output buffers of the evaluated program, like GHCi does after each statement.
-- A statically linked executor gives the program its own buffers, so unflushed output could be lost.
-- Errors are ignored to avoid masking the program's result.
flushInterpHandles :: HscEnv -> IO ()
flushInterpHandles env =
  void $ try @SomeException do
    evalIO (hscInterp env) =<< loadVar env gHC_INTERNAL_GHCI_HELPERS "flushAll"

-- | Load the modules of the request, then run the entry point.
-- Loading is exclusive, while running may overlap with other requests.
-- Loading errors are thrown, whereas errors in the entry point are reported as its result.
loadAndRun :: Executor -> GbcEvaluation -> IO (Either ExecutorError EvalReport)
loadAndRun var request =
  runExceptT do
    (env, entry) <- withExceptT LoadFailed (ExceptT (loadExclusively var request))
    lift (runMain env request.target entry `finally` flushInterpHandles env)

-- | Handle a request to run precompiled bytecode.
-- While it runs, the output of the thread is sent to the caller.
evaluateStagedGbc :: Executor -> Attach -> GbcEvaluation -> IO (Either ExecutorError EvalReport)
evaluateStagedGbc var attach request =
  runExceptT do
    unless support_Gbc do
      throwE (LoadFailed "Staged GBC evaluation requires a GHC with the GBC backport")
    ExceptT (withAttached attach (loadAndRun var request))
