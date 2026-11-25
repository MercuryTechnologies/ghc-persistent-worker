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

data CachedModule =
  CachedModule {
    source :: OsPath,
    modules :: [JsonFs ModuleName],
    packages :: [CachedPackageDep],
    flags :: [String],
    -- | The units imported by the module that are outside of the build. They
    -- contain toolchain packages and static units.
    --
    -- GHC 9.14's module graph records them as edges to external units, which a
    -- restored module needs as much as a fresh one.
    --
    -- Set to an empty list when reading CachedModules written before this field
    -- existed.
    units :: [JsonFs UnitId]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON)

-- Compat instance for the legacy schema that uses @sources@.
instance FromJSON CachedModule where
  parseJSON =
    withObject "CachedModule" \ o -> do
      mb_source <- o .:? "source"
      mb_sources <- o .:? "sources"
      modules <- o .: "modules"
      packages <- o .: "packages"
      flags <- fold <$> o .:? "flags"
      units <- fold <$> o .:? "units"
      case (mb_source, mb_sources) of
        (Just source, _) -> pure CachedModule {source=toOsPath source,..}
        (Nothing, Just (source : _)) -> pure CachedModule {source=toOsPath source,..}
        (Nothing, Just _) -> fail "No 'source' and 'sources' does not contain exactly one element"
        (Nothing, Nothing) -> fail "Neither 'source' nor 'sources'"

-- | The fields of this type need to be kept compatible with those of
-- 'Types.BuildPlan.BuildPlanSchema'. See the documentation of BuildPlanSchema
-- for details.
data CachedUnit =
  CachedUnit {
    build_plan :: Maybe (Map (JsonFs ModuleName) CachedModule),
    cache :: Maybe (Map (JsonFs ModuleName) CachedModule),
    is_binary :: Maybe Bool,
    unit_args :: Maybe OsPath,
    unit_buck_args :: Maybe OsPath,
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
