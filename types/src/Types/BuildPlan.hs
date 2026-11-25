{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE NoFieldSelectors #-}

module Types.BuildPlan where

import Data.Aeson (FromJSON (..), FromJSONKey, ToJSON (..), ToJSONKey, Value (..))
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import Data.String (IsString)
import GHC (HscEnv, ModSummary, moduleNameString, ms_mod_name)
import GHC.Data.FastString (unpackFS)
import GHC.Generics (Generic)
import GHC.IsList (IsList (..))
import GHC.Types.Unique.Map (UniqMap)
import GHC.Unit (GenericUnitInfo (..), PackageName (..), UnitInfo)
import GHC.Unit.Module (IsBootInterface (..), ModuleName (..), UnitId (..))
import GHC.Unit.Module.Graph (ModuleGraph, NodeKey)
import GHC.Unit.Module.ModSummary (isBootSummary)
import GHC.Utils.Outputable (Outputable (..), text)
import System.OsPath.Extra (OsPath)
import Types.CachedDeps (CachedModule, CachedUnit (..), JsonFs (..))
import Types.Imports (ImportUnit, Imports)

data Dep =
  Dep {
    name :: ModuleName,
    unit :: UnitId
  }

data PackageDep =
  PackageDep {
    id :: JsonFs UnitId,
    name :: PackageKey,
    modules :: [JsonFs ModuleName]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

newtype Preprocessor =
  Preprocessor (Maybe String)
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)

-- | The specific representation of a package name used by Buck.
-- If a unit is a Cabal sublibrary, the key will consist of both names, formatted @package:library@.
-- For home units, this is simply the name, while toolchain deps may include the Cabal hash suffix.
newtype PackageKey =
  PackageKey String
  deriving stock (Eq, Show, Ord)
  deriving newtype (FromJSON, FromJSONKey, ToJSON, ToJSONKey, IsString, Semigroup, Monoid)

packageKey :: UnitInfo -> PackageKey
packageKey unit =
  PackageKey (maybe name withLibName (unitComponentName unit))
  where
    PackageName nameFS = unitPackageName unit
    name = unpackFS nameFS
    withLibName (PackageName c) = name ++ ":" ++ unpackFS c

-- | All data required to compute the individual build plan fields for one home module.
data BuildPlanModule =
  BuildPlanModule {
    source :: OsPath,
    -- Legacy field
    sources :: [OsPath],
    boot :: Bool,
    modules :: [(ModuleKey, JsonFs ModuleName)],
    modulesBoot :: [(ModuleKey, JsonFs ModuleName)],
    packages :: [PackageDep],
    thEnabled :: Bool,
    preprocessor :: Preprocessor,
    flags :: [String]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | Generalized module name for external build tool consumption.
-- Boot modules are marked by a @-boot@ suffix, e.g. @Project.App-boot@.
newtype ModuleKey =
  ModuleKey String
  deriving stock (Eq, Show, Ord)
  deriving newtype (FromJSON, FromJSONKey, ToJSON, ToJSONKey, IsString, Semigroup, Monoid)

instance Outputable ModuleKey where
  ppr (ModuleKey k) = text k

moduleKey :: ModuleName -> ModuleKey
moduleKey name =
  ModuleKey (moduleNameString name)

moduleKeyBoot :: ModuleName -> ModuleKey
moduleKeyBoot name =
  ModuleKey (moduleNameString name) <> "-boot"

summaryModuleKey :: ModSummary -> ModuleKey
summaryModuleKey summary
  | IsBoot <- isBootSummary summary
  = moduleKeyBoot name
  | otherwise
  = moduleKey name
  where
    name = ms_mod_name summary

-- | Maps modules in the home unit to modules from other packages it depends on, grouped by the package name.
-- These can be other home units or toolchain packages.
newtype PackageDeps =
  PackageDeps { modules :: Map ModuleKey (Map PackageKey [JsonFs ModuleName]) }
  deriving stock (Eq, Show)
  deriving newtype (FromJSON, ToJSON)

instance IsList PackageDeps where
  type Item PackageDeps = (ModuleKey, (Map PackageKey [JsonFs ModuleName]))
  fromList = PackageDeps . fromList
  toList = toList . (.modules)

-- | Merges package deps for the same module, but not the modules in a package dep.
unionPackageDepsDeep :: PackageDeps -> PackageDeps -> PackageDeps
unionPackageDepsDeep (PackageDeps l) (PackageDeps r) = PackageDeps (Map.unionWith (<>) l r)

-- | Ignores package deps for the same module in the right operand.
unionPackageDepsShallow :: PackageDeps -> PackageDeps -> PackageDeps
unionPackageDepsShallow (PackageDeps l) (PackageDeps r) = PackageDeps (l <> r)

-- | The JSON protocol for communication with Buck.
-- This is the primary output of a metadata step, used by Buck to compute edges of the build graph, in order to
-- invalidate build artifacts when local modules or external dependencies change.
--
-- See 'Types.Args.BuildPlanField' for an explanation of the fields.
--
-- Note that 'Types.CachedDeps.CachedUnit' is used to decode the JSON produced
-- with this schema, so the fields in both types need to be kept compatible.
data BuildPlanSchema =
  BuildPlanSchema {
    exposed_modules :: Maybe (Set ModuleKey),
    module_graph :: Maybe (Map ModuleKey [ModuleKey]),
    package_deps :: Maybe PackageDeps,
    project_deps :: Maybe PackageDeps,
    toolchain_deps :: Maybe PackageDeps,
    th_modules :: Maybe (Set ModuleKey),
    cache :: Maybe (Map ModuleKey CachedModule),
    -- | Each module's imports, the same as in its @cache@ entry, written from
    -- the same map. They are a field of their own for buck2-haskell, which
    -- reads them to compute the edges of its build graph, while @cache@ is
    -- read back only by the worker, to restore the module's node. The older
    -- form of the same edges, without levels, is @module_graph@ for modules of
    -- the unit and @package_deps@ for other units, kept until buck2-haskell
    -- reads @imports@ instead.
    imports :: Maybe (Map ModuleKey Imports),
    -- | The units that the field @imports@ mentions, each with its package name,
    -- which buck2-haskell uses to identify dependencies on other units.
    units :: Maybe [ImportUnit]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | A function to enroll the type-checker in checking that the fields of
-- 'CachedUnit' and 'BuildPlanSchema' are compatible for JSON decoding.
--
-- See 'BuildPlanSchema' for details.
_compatCachedUnitBuildPlanSchema :: CachedUnit -> BuildPlanSchema -> ()
_compatCachedUnitBuildPlanSchema cu bps =
    () `const` asTypeOf (fmap (Map.mapKeys compatCacheKeys) cuCache) bpsCache
  where
    -- Compile-time check: If the programmer changes the name of the field
    -- ChachedUnit.cache, or BuildPlanSchema.cache, this pattern matches will
    -- need to be updated. The programmer is responsible for ensuring that the
    -- names are the same for both fields.
    CachedUnit {cache = cuCache} = cu
    BuildPlanSchema {cache = bpsCache} = bps

    -- Compile-time check: If the programmer changes the type of
    -- CachedUnit.cache or BuildPlanSchema.cache, this type signature will need
    -- to be updated. The programmer is responsible for making sure that the
    -- argument and the result have JSON representations that are compatible.
    compatCacheKeys :: JsonFs ModuleName -> ModuleKey
    compatCacheKeys = undefined

data BuildPlanJson =
  BuildPlanJson {
    legacy :: Maybe (Map ModuleKey BuildPlanModule),
    schema :: BuildPlanSchema
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BuildPlanJson where
  toJSON BuildPlanJson {..} =
    case toJSON schema of
      Object values
        | Just legacyData <- legacy
        , Object legacyValues <- toJSON legacyData
        -> Object (values <> legacyValues)
      value -> value

-- | Since the legacy format is merged into the schema when writing, we cannot support it for incremental build plans.
instance FromJSON BuildPlanJson where
  parseJSON v = do
    schema <- parseJSON v
    pure BuildPlanJson {legacy = Nothing, schema}

-- | The final result of build plan generation.
data BuildPlan =
  BuildPlan {
    -- | The module graph is stored in the worker state.
    graph :: ModuleGraph,
    -- | The payload is written to a JSON file for Buck.
    json :: BuildPlanJson
  }

-- | Precomputed data used by all module entries.
data BuildPlanEnv =
  BuildPlanEnv {
    hsc_env :: HscEnv,

    -- | Preprocessor specified as a CLI arg, rather than in a module header.
    globalPreprocessor :: Preprocessor,

    -- | Canonical unit names that include Cabal sublibrary suffixes.
    unitNames :: UniqMap UnitId PackageKey,

    homeUnitIds :: Set UnitId,

    -- | Memory efficiency map for dependencies within the home unit.
    -- This avoids converting @ModuleName@ to @ModuleKey@ repeatedly.
    homeModules :: Map NodeKey (Either (ModuleKey, JsonFs ModuleName) (ModuleKey, JsonFs ModuleName)),

    -- | Memory efficiency map for dependencies on other units.
    -- The alternative would be to construct 'Dep' in 'modulePackageDeps' for each entry.
    -- While that data type is very small, it would result in thousands of redundant constructors, which consumes quite
    -- a bit of memory.
    packageModules :: Map NodeKey Dep
  }
