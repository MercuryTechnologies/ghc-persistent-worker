module Internal.BuildPlan.Json where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Coerce (coerce)
import Data.Map (Map)
import qualified Data.Map.Merge.Strict as Map
import Data.Map.Merge.Strict (dropMissing, preserveMissing, zipWithMatched)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Set (Set)
import GHC.Unit.Module (ModuleName (..), UnitId)
import qualified System.File.OsPath as OsPath
import System.OsPath.Extra (OsPath)
import Types.Args (Args (..), BuildPlanField (..))
import Types.BuildPlan (
  BuildPlan (..),
  BuildPlanJson (..),
  BuildPlanModule (..),
  BuildPlanSchema (..),
  ModuleKey (..),
  PackageDep (..),
  PackageDeps (..),
  PackageKey (..),
  unionPackageDepsDeep,
  )
import Types.CachedDeps (CachedModule (..), JsonFs (..))
import Types.Imports (ImportUnit, Imports)

--- | Modules available for import downstream.
fieldExposedModules :: Map ModuleKey BuildPlanModule -> Set ModuleKey
fieldExposedModules =
  Map.keysSet
  .
  Map.filter \ BuildPlanModule {boot} -> not boot

-- | Dependencies within the current unit, including boot files indicated by the suffix @-boot@.
fieldModuleGraph :: Map ModuleKey BuildPlanModule -> Map ModuleKey [ModuleKey]
fieldModuleGraph =
  fmap \ BuildPlanModule {modules, modulesBoot} -> (fst <$> modules) <> (fst <$> modulesBoot)

-- | Dependencies on other home units.
fieldPackageDeps :: Map ModuleKey BuildPlanModule -> PackageDeps
fieldPackageDeps =
  PackageDeps
  .
  fmap \ BuildPlanModule {packages} ->
    Map.fromList [(name, modules) | PackageDep {name, modules} <- packages]

-- | Modules with TH extensions enabled.
fieldThModules :: Map ModuleKey BuildPlanModule -> Set ModuleKey
fieldThModules =
  Map.keysSet
  .
  Map.filter \ BuildPlanModule {thEnabled} -> thEnabled

-- | The data to restore each module's graph node from: its source file path, its
-- flags, and its imports, one per edge of the node GHC builds.
fieldCache ::
  -- | Each module's imports, as in 'assembleFields'.
  Map ModuleKey Imports ->
  Map ModuleKey BuildPlanModule ->
  Map ModuleKey CachedModule
fieldCache imports =
  Map.mapWithKey \ key BuildPlanModule {source, flags} ->
    CachedModule {source, flags, imports = Map.findWithDefault mempty key imports}

-- | Append externally resolved package deps to each module.
mergePackageDeps ::
  Map ModuleKey (Map UnitId (PackageKey, [ModuleName])) ->
  Map ModuleKey BuildPlanModule ->
  Map ModuleKey BuildPlanModule
mergePackageDeps =
  Map.merge dropMissing preserveMissing (zipWithMatched combine)
  where
    combine _ deps BuildPlanModule {..} = BuildPlanModule {packages = packages ++ packageDeps deps, ..}

    packageDeps deps =
      [
        PackageDep {id = JsonFs unit, name, modules = coerce modules}
        | (unit, (name, modules)) <- Map.toList deps
      ]

-- | Create the final payload of the build plan JSON.
-- Include only the fields selected on the command line by the option @--fields@.
--
-- A module's imports from units outside the build, as
-- 'Internal.BuildPlan.External.unitImports' resolves them, are of two kinds:
--
-- * Toolchain packages, from the package databases of the toolchain.
-- * Static units, the units of the project that a metadata request with
--   static dependency units makes visible as external packages, through a
--   synthetic package database (see
--   'Internal.Metadata.Static.prepareStaticSession').
--
-- The toolchain dependencies are those imports without the static units.
assembleFields ::
  Set BuildPlanField ->
  -- | Each module's imports, one per edge of its node, in the shape of GHC's
  -- @-dep-json@.
  Map ModuleKey Imports ->
  -- | The units those imports name, with their package names.
  [ImportUnit] ->
  -- | The toolchain dependencies.
  Map ModuleKey (Map UnitId (PackageKey, [ModuleName])) ->
  Map ModuleKey BuildPlanModule ->
  BuildPlanJson
assembleFields fields imports units toolchainDeps modules =
  BuildPlanJson {
    legacy = fieldIf FieldLegacy (mergePackageDeps toolchainDeps modules),
    schema = BuildPlanSchema {
      exposed_modules = fieldIf FieldExposedModules (fieldExposedModules modules),
      module_graph = fieldIf FieldModuleGraph (fieldModuleGraph modules),
      package_deps = fieldIf FieldPackageDeps (unionPackageDepsDeep toolchainDepsPayload projectDeps),
      project_deps = fieldIf FieldProjectDeps projectDeps,
      toolchain_deps = fieldIf FieldToolchainDeps toolchainDepsPayload,
      th_modules = fieldIf FieldThModules (fieldThModules modules),
      cache = fieldIf FieldCache (fieldCache imports modules),
      imports = fieldIf FieldImports imports,
      units = fieldIf FieldUnits units
    }
  }
  where
    projectDeps = fieldPackageDeps modules

    toolchainDepsPayload = coerce (fmap (Map.fromList . Map.elems) toolchainDeps)

    fieldIf :: forall a . BuildPlanField -> a -> Maybe a
    fieldIf key value = if Set.member key fields then Just value else Nothing

-- | Write a JSON file for the given build plan.
writeBuildPlan :: OsPath -> BuildPlan -> IO ()
writeBuildPlan path BuildPlan {json} =
  OsPath.writeFile path (Aeson.encode json)

-- | Write the build plan JSON, passing through additional paths required by the Buck rules.
writeBuildPlanWith :: Args -> OsPath -> BuildPlan -> IO ()
writeBuildPlanWith args path BuildPlan {json} =
  OsPath.writeFile path (Aeson.encode (withExtras json))
  where
    withExtras value =
      case Aeson.toJSON value of
        Aeson.Object o -> Aeson.Object (KeyMap.union (KeyMap.fromList extraFields) o)
        v -> v

    extraFields =
      [
        ("is_binary", Aeson.toJSON args.isBinary),
        ("unit_args", nullableString args.unitArgsPath),
        ("unit_buck_args", nullableString args.unitBuckArgsPath),
        ("dep_units", nullableString args.depUnitsPath)
      ]

    nullableString = maybe Aeson.Null (Aeson.toJSON @String)
