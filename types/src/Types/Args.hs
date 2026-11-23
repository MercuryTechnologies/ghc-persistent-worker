{-# LANGUAGE DeriveAnyClass, NoFieldSelectors #-}

module Types.Args where

import Data.Aeson (FromJSON (..), ToJSON (..))
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Map.Strict ((!?))
import GHC.Generics (Generic)
import GHC.Paths (libdir)
import GHC.Unit (UnitId (..))
import GHC.Utils.Outputable (showPprUnsafe)
import System.OsPath.Extra (OsPath, toOsPath)
import Types.CachedDeps (CachedBuildPlans, CachedDeps, JsonFs (..))
import Types.Settings (Settings, defaultSettings)
import Types.Target (ModuleTarget)
import Types.BuildPlan (ModuleKey)

newtype TargetId = TargetId {string :: String}
  deriving newtype (Show, Eq, Ord, FromJSON, ToJSON)

newtype UnitName =
  UnitName UnitId
  deriving stock (Eq)

instance ToJSON UnitName where
  toJSON (UnitName uid) = toJSON (JsonFs uid)

instance FromJSON UnitName where
  parseJSON = fmap fromJsonFs . parseJSON
    where
      fromJsonFs (JsonFs uid) = UnitName uid

instance Show UnitName where
  show (UnitName uid) = showPprUnsafe uid

-- | Fields in the build plan JSON.
-- These are used by Buck for separate purposes and can be enabled selectively via the CLI option @--fields@.
data BuildPlanField =
  -- | A list of the unit's modules available for import.
  FieldExposedModules
  |
  -- | A mapping from module names to dependency module names, representing the unit's local dep graph.
  -- Keys may have the suffix @-boot@ to distinguish boot modules.
  FieldModuleGraph
  |
  -- | A nested mapping from modules to units to dependency module names, representing the unit's package dependencies.
  -- These include both other units in the project and toolchain dependencies.
  FieldPackageDeps
  |
  -- | A nested mapping from modules to units to dependency module names, representing the unit's dependencies on other
  -- home units.
  -- This is not used at the moment, but might help improve Buck performance at some point.
  FieldProjectDeps
  |
  -- | A nested mapping from modules to units to dependency module names, representing the unit's toolchain
  -- dependencies.
  -- This is not used at the moment, but might help improve Buck performance at some point.
  FieldToolchainDeps
  |
  -- | A list of the unit's modules in which TH extensions are enabled.
  FieldThModules
  |
  -- | A mapping from modules to the information required to restore the module graph from cache upon recompilation.
  FieldCache
  |
  -- | A mapping from modules to their imports, one per edge of the module
  -- graph, in the shape of GHC's @-dep-json@, by unit and with their import
  -- levels.
  FieldImports
  |
  -- | The units that are mentioned in the "imports" field of a build plan,
  -- each with its package name, as GHC's @-dep-json@ lists them.
  FieldUnits
  |
  -- | The schema used before the restructuring.
  FieldLegacy
  deriving stock (Eq, Show, Ord, Enum, Bounded, Generic)
  deriving anyclass (FromJSON, ToJSON)

-- | The JSON key used for a field.
buildPlanKey :: BuildPlanField -> String
buildPlanKey = \case
  FieldExposedModules -> "exposed_modules"
  FieldModuleGraph -> "module_graph"
  FieldPackageDeps -> "package_deps"
  FieldProjectDeps -> "project_deps"
  FieldToolchainDeps -> "toolchain_deps"
  FieldThModules -> "th_modules"
  FieldCache -> "cache"
  FieldImports -> "imports"
  FieldUnits -> "units"
  FieldLegacy -> "legacy"

-- | When @--fields@ wasn't specified or is @all@, this is the default.
buildPlanAll :: NonEmpty BuildPlanField
buildPlanAll = [minBound .. maxBound]

-- | Avoid having to maintain a second mapping by pattern match in @parseBuildPlanKey@.
fieldsByKey :: Map String BuildPlanField
fieldsByKey =
  Map.fromList [(buildPlanKey f, f) | f <- toList buildPlanAll]

-- | Parse a key used by @--fields@.
parseBuildPlanKey :: String -> Maybe BuildPlanField
parseBuildPlanKey name = fieldsByKey !? name

data Args =
  Args {
    topdir :: Maybe String,
    workerTargetId :: Maybe TargetId,
    binPath :: [OsPath],
    tempDir :: Maybe OsPath,
    unit :: Maybe UnitName,
    buildPlan :: Maybe OsPath,
    -- | The build plan fields included in the JSON.
    fields :: Maybe (NonEmpty BuildPlanField),
    moduleTarget :: Maybe ModuleTarget,
    ghcOptions :: [String],
    perModuleFlags :: Map ModuleKey [String],
    cachedBuildPlans :: Maybe CachedBuildPlans,
    staticBuildPlans :: Maybe CachedBuildPlans,
    cachedDeps :: Maybe CachedDeps,
    homeUnit :: Maybe OsPath,
    isBinary :: Bool,
    settings :: Settings,
    unitArgsPath :: Maybe String,
    unitBuckArgsPath :: Maybe String,
    depUnitsPath :: Maybe String,
    -- | The expression to evaluate, in evaluation mode.
    expression :: Maybe String,
    -- | Name used to tag log output for evaluation mode.
    evalTargetName :: Maybe String,
    -- | Interpret an @IO (Int, Int)@ result of 'expression' as @(total, failed)@, failing the evaluation if @failed /= 0@.
    evalCountFailures :: Bool,
    -- | Id of the executor process for evaluation mode.
    executor :: Maybe String,
    -- | Environment variables to set in the executor process while running the expression.
    evalEnv :: [(String, String)]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

emptyArgs :: Map String String -> Args
emptyArgs env =
  Args {
    topdir = Just libdir,
    workerTargetId = Nothing,
    binPath = [],
    tempDir = toOsPath <$> (env !? "TMPDIR"),
    unit = Nothing,
    buildPlan = Nothing,
    fields = Nothing,
    moduleTarget = Nothing,
    ghcOptions = [],
    perModuleFlags = Map.empty,
    cachedBuildPlans = Nothing,
    staticBuildPlans = Nothing,
    cachedDeps = Nothing,
    homeUnit = Nothing,
    isBinary = False,
    settings = defaultSettings,
    unitArgsPath = Nothing,
    unitBuckArgsPath = Nothing,
    depUnitsPath = Nothing,
    expression = Nothing,
    evalTargetName = Nothing,
    evalCountFailures = False,
    executor = Nothing,
    evalEnv = []
  }
