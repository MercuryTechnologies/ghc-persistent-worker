{-# LANGUAGE DeriveAnyClass #-}

module Types.CachedDeps (
  module Types.CachedDeps,
  module Types.JsonFs,
) where

import Data.Aeson (
  FromJSON (..),
  ToJSON (..),
  withObject,
  (.:),
  (.:?),
  )
import Data.Foldable (fold)
import Data.Map.Strict (Map)
import GHC (ModuleName (..))
import GHC.Generics (Generic)
import GHC.Unit (UnitId (..))
import System.OsPath.Extra (OsPath, toOsPath)
import Types.Imports (Import (..), ImportLevel (..), Imports, singleImport)
import Types.JsonFs

-- | A cross-package dependency within the project provided by Buck.
data CachedDep =
  CachedDep {
    name :: JsonFs ModuleName,
    package :: JsonFs UnitId
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | The data Buck provides in order to restore the state when recompiling after restart.
newtype CachedDeps =
  CachedDeps [CachedDep]
  deriving stock (Eq, Show, Generic)
  deriving newtype (FromJSON, ToJSON)

data CachedPackageDep =
  CachedPackageDep {
     id :: JsonFs UnitId,
     modules :: [JsonFs ModuleName]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

-- Compat instance for the legacy schema that uses @name@.
instance FromJSON CachedPackageDep where
  parseJSON =
    withObject "CachedPackageDep" \ o -> do
      mb_id <- o .:? "id"
      mb_name <- o .:? "name"
      modules <- o .: "modules"
      case (mb_id, mb_name) of
        (Just uid, _) -> pure CachedPackageDep {id = uid, modules}
        (Nothing, Just name) -> pure CachedPackageDep {id = name, modules}
        (Nothing, Nothing) -> fail "Neither 'id' nor 'name'"

-- | What the worker records of a module in the build plan's cache, to restore
-- its node in a later build:
--
-- * the file path to its source,
-- * its flags,
-- * and its imports, one per edge of the node GHC builds, in the shape of
--   GHC's @-dep-json@.
--
-- The worker writes every entry it reads, as it is in the keys of the actions
-- it runs, so an entry without @imports@ is an error, not an older format.
data CachedModule =
  CachedModule {
    source :: OsPath,
    flags :: [String],
    imports :: Imports
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

instance FromJSON CachedModule where
  parseJSON =
    withObject "CachedModule" \ o -> do
      source <- toOsPath <$> o .: "source"
      flags <- fold <$> o .:? "flags"
      imports <- o .: "imports"
      pure CachedModule {source, flags, imports}

-- | A module as buck2-haskell's own metadata tool records it, for a unit built
-- without the worker: the compiler's dependency output, with the module's
-- dependencies within the build and no levels.
data LegacyModule =
  LegacyModule {
    source :: OsPath,
    -- | Modules of the same unit.
    modules :: [JsonFs ModuleName],
    -- | Modules of other units of the build, grouped by unit.
    packages :: [CachedPackageDep],
    flags :: [String]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

-- Compat instance for the legacy schema that uses @sources@.
instance FromJSON LegacyModule where
  parseJSON =
    withObject "LegacyModule" \ o -> do
      mb_source <- o .:? "source"
      mb_sources <- o .:? "sources"
      modules <- o .: "modules"
      packages <- o .: "packages"
      flags <- fold <$> o .:? "flags"
      case (mb_source, mb_sources) of
        (Just source, _) -> pure LegacyModule {source=toOsPath source,..}
        (Nothing, Just (source : _)) -> pure LegacyModule {source=toOsPath source,..}
        (Nothing, Just _) -> fail "No 'source' and 'sources' does not contain exactly one element"
        (Nothing, Nothing) -> fail "Neither 'source' nor 'sources'"

-- | A module of the given unit, recorded without the worker, as a cache entry:
-- each of its dependencies is read as an import at the normal level.
legacyCachedModule :: JsonFs UnitId -> LegacyModule -> CachedModule
legacyCachedModule unit LegacyModule {source, modules, packages, flags} =
  CachedModule {
    source,
    flags,
    imports =
      foldMap (singleImport unit . normal) modules
      <> foldMap (\ dep -> foldMap (singleImport dep.id . normal) dep.modules) packages
  }
  where
    normal name = Import {name, level = NormalLevel, boot = False}

-- | A unit's build plan, as the worker reads it back to restore the unit in a
-- later build.
--
-- A unit has one of 'cache' and 'build_plan', depending on how its metadata
-- step ran: with the worker, which writes 'cache', or without it, which leaves
-- buck2-haskell's own metadata tool to write 'build_plan'. When both are
-- present, 'cache' is read and 'build_plan' ignored, as
-- @Internal.Cache.Metadata.unitModules@ does.
--
-- The fields of this type need to be kept compatible with those of
-- 'Types.BuildPlan.BuildPlanSchema'. See the documentation of BuildPlanSchema
-- for details.
data CachedUnit =
  CachedUnit {
    -- | The modules of a unit built without the worker, as buck2-haskell's
    -- metadata tool records them, read as cache entries.
    build_plan :: Maybe (Map (JsonFs ModuleName) LegacyModule),
    -- | The worker's entry for each module of a unit built with the worker.
    cache :: Maybe (Map (JsonFs ModuleName) CachedModule),
    -- | Whether the unit is the main unit of an executable.
    is_binary :: Maybe Bool,
    -- | A file with the GHC arguments of the unit, from which the restore
    -- recreates its unit state.
    unit_args :: Maybe OsPath,
    -- | A file with the arguments Buck passed to the unit's metadata step.
    unit_buck_args :: Maybe OsPath,
    -- | A file naming the build plans of the units this unit depends on,
    -- which the restore loads first.
    dep_units :: Maybe OsPath
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data CachedBuildPlan =
  CachedBuildPlan {
    name :: JsonFs UnitId,
    build_plan :: OsPath
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | Sorted in dependency order by Buck.
newtype CachedBuildPlans =
  CachedBuildPlans [CachedBuildPlan]
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)
