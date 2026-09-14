module GhcServer.Build.Metadata where

import Control.Monad.Extra (ifM)
import Control.Monad.Trans.Except (runExceptT)
import qualified Data.Text as Text
import Data.Text (Text)
import GhcServer.Cabal.ExtDeps (ensureExtDepsDb)
import GhcServer.Cache (buildDepPlans, writeUnitCache)
import GhcServer.Data.BuildEnv (BuildEnv (..))
import GhcServer.Data.BuildEvent (BuildEvent (..), logEvent)
import GhcServer.Data.Unit (Project (..), Unit (..), unitSources)
import GhcServer.Log (instrumentLogger)
import Internal.Metadata (computeMetadata)
import Prelude hiding (log)
import System.OsPath (OsPath, osp, (</>))
import System.OsPath.Extra (fromOsPath, toOsPath)
import Types.Api (UnitName (..), eventsNoop)
import Types.Args (Args (..))
import Types.CachedDeps (CachedBuildPlans)
import Types.Env (Env (..))
import Types.Log (Logger (..))

-- | Static GHC arguments used for every metadata step.
--
-- These enable dynamic linking, bytecode generation, and explicit package management.
staticMetaArgs :: [String]
staticMetaArgs =
  [
    "-i",
    "-hide-all-packages",
    "-include-pkg-deps",
    "-no-link",
    "-dynamic",
    "-fbyte-code-and-object-code",
    "-fprefer-byte-code",
    "-fPIC",
    "-osuf", "dyn_o",
    "-hisuf", "dyn_hi",
    "-package", "base"
  ]

-- | Construct the GHC CLI arguments for a metadata step.
metadataArgs :: Args -> OsPath -> Maybe CachedBuildPlans -> Unit -> Args
metadataArgs base outputDir cachedPlans unit =
  base {
    buildPlan = Just buildPlanPath,
    cachedBuildPlans = cachedPlans,
    ghcOptions =
      staticMetaArgs
      ++ unit.ghcArgs
      ++ depFlags
      ++ [
        "-this-unit-id", Text.unpack unit.name.text,
        "-odir", fromOsPath outDir,
        "-hidir", fromOsPath outDir,
        "-stubdir", fromOsPath outDir,
        "-dep-makefile", "/dev/null"
      ]
  }
  where
    buildPlanPath = outDir </> [osp|build-plan.json|]

    outDir = outputDir </> toOsPath (Text.unpack unit.name.text)

    depFlags = concatMap depFlag unit.depUnits

    depFlag dep = ["-package-id", Text.unpack dep.text]

-- | Run the metadata step for a unit.
--
-- If the unit has external package dependencies, they are built into the Cabal store first.
-- The resulting package database is added to the unit's GHC arguments.
--
-- On success, this writes the unit's cache files.
--
-- Returns errors, empty on success, and the captured build log.
runMetadata :: BuildEnv -> Unit -> IO ([(UnitName, String)], [Text])
runMetadata buildEnv unit0 = do
  buildEnv.log.debug ("Metadata: " <> name.text)
  logEvent buildEnv.events (MetadataRan name)
  withExtDeps unit0 (instrumentLogger buildEnv.instrChan (Text.unpack name.text ++ ":metadata") buildEnv.log)
  where
    name = unit0.name
    withExtDeps unit logger
      | null unit.extDeps = run unit logger
      | otherwise =
        ensureExtDepsDb buildEnv logger >>= \case
          Left err -> pure ([(name, "External dependency build failed: " ++ err)], [])
          Right dbPath -> run (unit {ghcArgs = ["-package-db", fromOsPath dbPath] ++ unit.ghcArgs}) logger

    run unit logger = do
      cachedPlans <- buildDepPlans buildEnv.project.depGraph unit
      let args = metadataArgs buildEnv.baseArgs buildEnv.outputDir (Just cachedPlans) unit
          sourcePaths = fromOsPath <$> unitSources unit
          env = Env {
            log = logger,
            state = buildEnv.stateVar,
            args = args {ghcOptions = args.ghcOptions ++ sourcePaths}
          }
      ifM (fst <$> computeMetadata eventsNoop env) (success unit (Just cachedPlans) args logger) (failure logger)

    success unit cachedPlans args logger = do
      cacheResult <- case args.buildPlan of
        Nothing -> pure (Right ())
        Just buildPlan -> runExceptT (writeUnitCache logger unit.cache cachedPlans buildPlan args.ghcOptions)
      case cacheResult of
        Left err -> do
          captured <- logger.flush
          pure ([(name, "Cache write failed: " ++ Text.unpack err)], captured)
        Right () -> do
          captured <- logger.flush
          pure ([], captured)

    failure logger = do
      details <- Text.unlines <$> logger.flush
      pure ([(name, "Metadata failed:\n" ++ Text.unpack details)], [])
