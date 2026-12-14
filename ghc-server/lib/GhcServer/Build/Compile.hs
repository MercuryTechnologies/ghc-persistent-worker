module GhcServer.Build.Compile where

import Data.Text (Text)
import qualified Data.Text as Text
import GHC (ModuleName, mkModule, moduleNameString)
import Control.Monad.IO.Class (liftIO)
import GHC.Unit.Types (stringToUnit)
import GhcServer.Cache (loadHomeUnitCache)
import GhcServer.Data.BuildEnv (BuildEnv (..))
import GhcServer.Data.Unit (Unit (..))
import GhcServer.Log (emitEvent, instrumentLogger, withBuildLog)
import Internal.Compile.Make (compileModuleWithDepsInHpt, readFixedNodeFlags)
import Internal.Log.Logger (renderSDoc)
import Internal.Session (withGhcMakeModule)
import Internal.State (stateHooksNoop)
import Prelude hiding (log)
import System.Directory.OsPath (createDirectoryIfMissing)
import System.OsPath ((</>))
import System.OsPath.Extra (toOsPath)
import Types.Api (Event (..), Events (..), RequestId (..), UnitName (..), eventsForRequest)
import Types.Args (Args (..))
import Types.BuckArgs (IsInterpreted (..))
import Types.CachedDeps (CachedDeps)
import Types.Env (Env (..))
import Types.Log (Logger (..))
import Types.Target (ModuleTarget (..), TargetSpec (..))

-- | Drop the 'CompileStart' and 'CompileEnd' events, for callers that report task boundaries themselves.
eventsWithoutTasks :: Events -> Events
eventsWithoutTasks events =
  Events {
    publish = \ event ->
      case event (RequestId 0) of
        CompileStart {} -> pure ()
        CompileEnd {} -> pure ()
        _ -> events.publish event
  }

-- | Construct a 'ModuleTarget' for a named module in a given unit.
moduleTarget :: UnitName -> ModuleName -> ModuleTarget
moduleTarget name modName =
  ModuleTarget {
    module_ = mkModule (stringToUnit (Text.unpack name.text)) modName
  }

-- | Run an action in a GHC session scoped to a single module of a unit.
--
-- A per-module temp directory is created and the unit's home-unit cache is restored.
-- The captured log is returned alongside the action's result.
--
-- @label@ distinguishes sessions for the same module in the temp directory name and the log category.
withModuleSession ::
  BuildEnv ->
  Unit ->
  ModuleName ->
  Maybe String ->
  CachedDeps ->
  (Logger -> Env -> ModuleTarget -> IO a) ->
  IO (a, [Text])
withModuleSession buildEnv unit modName label cachedDeps use = do
  createDirectoryIfMissing True modTmpDir
  cachedUnit <- loadHomeUnitCache unit.cache
  withBuildLog \ taskLogger -> do
    let
      rawLogger = forwardDebug buildEnv.log taskLogger
      logger = instrumentLogger buildEnv.instrChan logCategory rawLogger
      args = buildEnv.baseArgs {
        tempDir = Just modTmpDir,
        homeUnit = cachedUnit,
        cachedDeps = Just cachedDeps
      }
      env = Env {log = logger, state = buildEnv.stateVar, args}
    result <- use logger env (moduleTarget unit.name modName)
    captured <- logger.flush
    pure (result, captured)
  where
    modBaseName = moduleNameString modName

    unitDir = toOsPath (Text.unpack unit.name.text)

    modTmpDir = buildEnv.tmpDir </> unitDir </> toOsPath (maybe modBaseName ((modBaseName ++ "-") ++) label)

    logCategory = Text.unpack unit.name.text ++ ":" ++ modBaseName ++ maybe "" (":" ++) label

-- | Additionally send the debug messages of the task logger to the main logger.
forwardDebug :: Logger -> Logger -> Logger
forwardDebug main task =
  task {debug, debugD = debug . renderSDoc}
  where
    debug message = task.debug message *> main.debug message

-- | Compile a single module within a unit, with the given dependencies for HPT pre-population.
compileSingleModule ::
  BuildEnv ->
  Unit ->
  ModuleName ->
  CachedDeps ->
  RequestId ->
  IO ([(UnitName, ModuleName, String)], [Text])
compileSingleModule buildEnv unit modName cachedDeps requestId = do
  (result, captured) <- withModuleSession buildEnv unit modName Nothing cachedDeps \ logger env target ->
    withGhcMakeModule stateHooksNoop Compiled target env \ _targetSpec -> do
      fixedNodeFlags <- liftIO (readFixedNodeFlags env)
      compileModuleWithDepsInHpt
        logger
        buildEnv.stateVar
        fixedNodeFlags
        (eventsWithoutTasks (eventsForRequest requestId (emitEvent buildEnv.instrChan)))
        (TargetModule target)
  pure $ case result of
    Just _ -> ([], captured)
    Nothing -> ([(unit.name, modName, "Compilation failed:\n" ++ Text.unpack (Text.unlines captured))], [])
