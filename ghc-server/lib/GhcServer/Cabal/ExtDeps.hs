-- | Build a Cabal project's external dependencies into the Cabal store, in-process.
--
-- This uses the project orchestration of @cabal-install@, like @cabal build --only-dependencies@.
-- Afterwards the store's package database contains every external dependency, so that GHC can
-- resolve the units' @-package@ flags with an additional @-package-db@ flag.
module GhcServer.Cabal.ExtDeps where

import Control.Concurrent.MVar (modifyMVar)
import Control.Exception (SomeAsyncException, SomeException, displayException, fromException, throwIO, try)
import Data.Char (isAlphaNum)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import Distribution.Client.Config (defaultStoreDir)
import Distribution.Client.DistDirLayout (CabalDirLayout (..), StoreDirLayout (..))
import qualified Distribution.Client.InstallPlan as InstallPlan
import Distribution.Client.InstallPlan (GenericPlanPackage (..))
import Distribution.Client.ProjectConfig.Types (
  ProjectConfig (..),
  ProjectConfigBuildOnly (..),
  ProjectConfigShared (..),
  )
import Distribution.Client.ProjectOrchestration (
  CurrentCommand (OtherCommand),
  ProjectBaseContext (..),
  ProjectBuildContext (..),
  establishProjectBaseContext,
  runProjectBuildPhase,
  runProjectPreBuildPhase,
  )
import Distribution.Client.ProjectPlanning (pruneInstallPlanToDependencies)
import Distribution.Client.ProjectPlanning.Types (
  ElaboratedConfiguredPackage (..),
  ElaboratedInstallPlan,
  ElaboratedSharedConfig (..),
  )
import Distribution.Package (HasUnitId (..))
import Distribution.Simple.Flag (toFlag)
import Distribution.Types.UnitId (UnitId)
import Distribution.Verbosity (verbose)
import GHC.Paths (ghc, libdir)
import GhcServer.Data.BuildEnv (BuildEnv (..))
import Prelude hiding (log)
import System.IO (stderr, stdout)
import System.IO.Silently (hCapture)
import System.OsPath (OsPath)
import System.OsPath.Extra (fromOsPath, toOsPath)
import Types.Log (Logger (..))

-- | Store directory scoped to this exact GHC build.
--
-- Cabal's default store directory is keyed only by the GHC version string.
-- Other builds of the same version may have populated it with ABI-incompatible packages,
-- which causes GHC panics.
-- Appending a sanitized form of the GHC library directory makes the store exclusive to this build.
scopedStoreDir :: IO OsPath
scopedStoreDir = do
  base <- defaultStoreDir
  pure (toOsPath (base ++ "-" ++ map sanitize libdir))
  where
    sanitize c = if isAlphaNum c then c else '-'

-- | Collect the 'UnitId's of the packages that are local to the project.
localUnitIds :: ElaboratedInstallPlan -> Set.Set UnitId
localUnitIds plan =
  Set.fromList [installedUnitId pkg | pkg <- InstallPlan.reverseTopologicalOrder plan, isLocal pkg]
  where
    isLocal (Configured elab) = elab.elabLocalToProject
    isLocal (Installed elab) = elab.elabLocalToProject
    isLocal (PreExisting _) = False

-- | Build a project's external dependencies into the store and return the resulting package database path.
--
-- The compiler is pinned to the server's own GHC to ensure ABI compatibility.
--
-- Cabal reports progress and failures by printing, so the output is captured, logged and appended to the
-- returned error on failure.
resolvePackageDb :: Logger -> OsPath -> IO (Either String OsPath)
resolvePackageDb logger projectDir = do
  logger.info ("Building external dependencies in-process via cabal-install for " <> Text.pack (fromOsPath projectDir))
  (captured, attempt) <- hCapture [stdout, stderr] (try build)
  logger.info (Text.pack captured)
  case attempt of
    Left (e :: SomeException)
      -- Async exceptions must propagate, they are not build failures.
      | Just asyncExc <- fromException e -> throwIO (asyncExc :: SomeAsyncException)
      | otherwise -> pure (Left (displayException e ++ "\n" ++ captured))
    Right dbPath -> pure (Right dbPath)
  where
    build = do
      storeDir <- scopedStoreDir
      let
        -- Force a serial build, so that @cabal-install@ doesn't re-exec this process as the
        -- @cabal@ executable to run @Setup.hs@, and drives it in-process instead.
        cliConfig =
          mempty {
            projectConfigShared =
              mempty {
                projectConfigProjectDir = toFlag (fromOsPath projectDir),
                projectConfigHcPath = toFlag ghc,
                -- See 'scopedStoreDir'.
                projectConfigStoreDir = toFlag (fromOsPath storeDir)
              },
            -- Verbosity of the per-package configure and build steps.
            projectConfigBuildOnly =
              mempty {
                projectConfigVerbosity = toFlag verbose
              }
          }
      ctx <- establishProjectBaseContext verbose cliConfig OtherCommand
      buildCtx <-
        runProjectPreBuildPhase verbose ctx \elaboratedPlan ->
          case pruneInstallPlanToDependencies (localUnitIds elaboratedPlan) elaboratedPlan of
            Left err -> fail ("Cannot prune install plan to dependencies: " ++ show err)
            Right pruned -> pure (pruned, Map.empty)
      outcomes <- runProjectBuildPhase verbose ctx buildCtx
      case [err | (_, Left err) <- Map.toList outcomes] of
        (err : _) -> fail ("Build failed: " ++ show err)
        [] ->
          pure (toOsPath (storePackageDBPath ctx.cabalDirLayout.cabalStoreDirLayout buildCtx.elaboratedShared.pkgConfigCompiler))

-- | Ensure the project's external dependencies have been built into the store.
--
-- The result is memoized, so the build runs only once, even if several units request it concurrently.
ensureExtDepsDb :: BuildEnv -> Logger -> IO (Either String OsPath)
ensureExtDepsDb env logger =
  modifyMVar env.extDepsDb \case
    Just cached -> pure (Just cached, cached)
    Nothing -> do
      result <- resolvePackageDb logger env.projectRoot
      pure (Just result, result)
