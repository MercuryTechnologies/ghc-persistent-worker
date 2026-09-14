-- | Unit and project types for the standalone GHC server.
module GhcServer.Data.Unit where

import Data.Map.Strict (Map)
import Data.String (IsString)
import qualified Data.Text as Text
import GHC (ModuleName, mkModuleName, moduleNameString)
import GHC.Data.Graph.Directed qualified as Graph
import GHC.Data.Graph.Directed (Graph)
import GHC.Unit (UnitId, stringToUnit)
import GHC.Unit.Types (toUnitId, unitIdString)
import GhcServer.Path (cacheDirName)
import System.OsPath (OsPath, osp, (</>))
import System.OsPath.Extra (toOsPath)
import Types.Api (UnitName (..))

-- | Convert a 'UnitName' to a GHC 'UnitId'.
unitId :: UnitName -> UnitId
unitId n =
  toUnitId (stringToUnit (Text.unpack n.text))

-- | Precomputed cache file paths for a unit, derived at project discovery time.
data UnitCache =
  UnitCache {
    -- | The cache subdirectory for this unit (@cache/unitName/@).
    dir :: OsPath,
    -- | Path to @cached_unit.json@.
    cachedUnitPath :: OsPath,
    -- | Path to @unit_args@.
    unitArgsPath :: OsPath,
    -- | Path to @dep_units.json@.
    depUnitsPath :: OsPath,
    -- | Path to @source_digests.json@.
    sourceDigestsPath :: OsPath
  }
  deriving stock (Show)

-- | Compute the absolute path to a module's @.dyn_hi@ file.
--
-- The path is @outputDir/unitId/ModuleName.dyn_hi@.
moduleHiPath :: OsPath -> UnitName -> ModuleName -> OsPath
moduleHiPath outputDir name modName =
  outputDir </> toOsPath (unitIdString (unitId name)) </> toOsPath (moduleNameString modName ++ ".dyn_hi")

-- | A unit discovered in the project, identified by its directory name.
data Unit =
  Unit {
    -- | Directory name, used as the unit identity.
    name :: UnitName,
    -- | Absolute path to the unit's directory.
    dir :: OsPath,
    -- | GHC CLI arguments read from @unit.json@.
    ghcArgs :: [String],
    -- | The unit's modules, each paired with the absolute path of its source file.
    modules :: [(ModuleName, OsPath)],
    -- | Names of home units that this unit depends on, as declared in @unit.json@.
    depUnits :: [UnitName],
    -- | Names of external package dependencies from the Cabal project.
    -- Empty for @unit.json@-based projects.
    -- These packages have to be built into the Cabal store before metadata can run.
    extDeps :: [UnitName],
    -- | Precomputed cache paths for this unit.
    cache :: UnitCache
  }
  deriving stock (Show)

-- | The absolute paths of all source files belonging to a unit.
unitSources :: Unit -> [OsPath]
unitSources unit =
  snd <$> unit.modules

-- | The type of a node in the unit dependency graph.
--
-- The key is the unit name and the payload is the unit's @cached_unit.json@ path.
type UnitDepNode = Graph.Node UnitName OsPath

-- | A project is the collection of all units in the build root.
data Project =
  Project {
    -- | All units, keyed by unit name.
    units :: Map UnitName Unit,
    -- | Directed dependency graph of units.
    -- Edges point from a unit to its direct dependencies.
    depGraph :: Graph UnitDepNode
  }

-- | A module name provided by the client, which hasn't been validated yet.
newtype ClientModule =
  ClientModule { text :: Text.Text }
  deriving stock (Show)
  deriving newtype (Eq, IsString)

-- | Convert a 'ClientModule' to a GHC 'ModuleName'.
clientModuleName :: ClientModule -> ModuleName
clientModuleName m =
  mkModuleName (Text.unpack m.text)

-- | Compute cache paths for a unit.
mkUnitCache :: OsPath -> UnitName -> UnitCache
mkUnitCache projectRoot name =
  UnitCache {
    dir = cDir,
    cachedUnitPath = cDir </> [osp|cached_unit.json|],
    unitArgsPath = cDir </> [osp|unit_args|],
    depUnitsPath = cDir </> [osp|dep_units.json|],
    sourceDigestsPath = cDir </> [osp|source_digests.json|]
  }
  where
    cDir = projectRoot </> cacheDirName </> toOsPath (Text.unpack name.text)
