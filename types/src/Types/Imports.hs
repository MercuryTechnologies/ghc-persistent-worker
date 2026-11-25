-- | A module's imports in the shape of GHC's @ghc -M -dep-json@ (GHC master,
-- @GHC.Driver.MakeFile@): a map from unit id to that unit's imported modules,
-- in which each entry is one edge of GHC's module graph, a module at an
-- import level, from its boot file or not.
--
-- In JSON, an import at the normal level and not from a boot file is a bare
-- module name; any other is an object that leaves out the defaults:
--
-- > {"a": ["A.Base", {"module": "A.TH", "level": "splice"}, {"module": "A.Types", "boot": true}]}
--
-- The encoding is GHC's byte for byte: units and entries in GHC's order (by
-- name, then level, then boot), and an entry's keys in the order @module@,
-- @level@, @boot@.
module Types.Imports (
  ImportLevel (..),
  Import (..),
  Imports (..),
  ImportUnit (..),
  singleImport,
  importsToList,
) where

import Data.Aeson (
  FromJSON (..),
  ToJSON (..),
  Value (..),
  object,
  pairs,
  withObject,
  withText,
  (.:),
  (.:?),
  (.=),
  )
import qualified Data.Aeson.Encoding as Encoding
import Data.Aeson.Key (Key)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import GHC (ModuleName (..))
import GHC.Unit (UnitId (..))
import Types.JsonFs (JsonFs (..))

-- | The import level, as GHC 9.14's @GHC.Types.Basic.ImportLevel@. GHC 9.10
-- has no levels: there, every import is at 'NormalLevel'.
data ImportLevel =
  NormalLevel
  |
  -- | @import splice@
  SpliceLevel
  |
  -- | @import quote@
  QuoteLevel
  deriving stock (Eq, Ord, Show, Enum, Bounded)

levelText :: ImportLevel -> Text
levelText = \case
  NormalLevel -> "normal"
  SpliceLevel -> "splice"
  QuoteLevel -> "quote"

instance ToJSON ImportLevel where
  toJSON = String . levelText
  toEncoding = Encoding.text . levelText

instance FromJSON ImportLevel where
  parseJSON =
    withText "ImportLevel" \case
      "normal" -> pure NormalLevel
      "splice" -> pure SpliceLevel
      "quote" -> pure QuoteLevel
      other -> fail ("unknown import level: " <> show other)

-- | One import of a module: one edge of its node in GHC's module graph. A
-- module imported at two levels is two imports.
--
-- The fields are in the order GHC sorts imports by.
data Import =
  Import {
    name :: JsonFs ModuleName,
    level :: ImportLevel,
    -- | Whether the import is of the module's boot file, @{-# SOURCE #-}@.
    boot :: Bool
  }
  deriving stock (Eq, Ord, Show)

-- | The keys GHC writes. Keys with the default value are dropped.
importPairs :: Import -> [(Key, Value)]
importPairs Import {name, level, boot} =
  [("module", toJSON name)]
  <> [("level", toJSON level) | level /= NormalLevel]
  <> [("boot", Bool True) | boot]

instance ToJSON Import where
  toJSON i@Import {name, level, boot}
    | level == NormalLevel, not boot = toJSON name
    | otherwise = object [k .= v | (k, v) <- importPairs i]

  toEncoding i@Import {name, level, boot}
    | level == NormalLevel, not boot = toEncoding name
    | otherwise = pairs (foldMap (uncurry (.=)) (importPairs i))

instance FromJSON Import where
  parseJSON = \case
    v@(String _) -> do
      name <- parseJSON v
      pure Import {name, level = NormalLevel, boot = False}
    v ->
      flip (withObject "Import") v \ o -> do
        name <- o .: "module"
        level <- fromMaybe NormalLevel <$> o .:? "level"
        boot <- fromMaybe False <$> o .:? "boot"
        pure Import {name, level, boot}

-- | A module's imports, by the unit of the imported module: the module's own
-- unit, other home units and units outside the build alike.
newtype Imports =
  Imports (Map (JsonFs UnitId) (Set Import))
  deriving stock (Eq, Show)

instance Semigroup Imports where
  Imports a <> Imports b = Imports (Map.unionWith Set.union a b)

instance Monoid Imports where
  mempty = Imports Map.empty

-- | One import from a unit.
singleImport :: JsonFs UnitId -> Import -> Imports
singleImport unit i = Imports (Map.singleton unit (Set.singleton i))

-- | Every import with its unit, in GHC's order: units by unit id, then a unit's
-- imports by module name, then level ('NormalLevel', 'SpliceLevel',
-- 'QuoteLevel'), then boot (non-boot first), with names compared lexically.
-- That is the order of the 'Ord' instances of the @Map UnitId (Set ImportDep)@
-- that GHC master's @GHC.Driver.MakeFile@ writes from.
importsToList :: Imports -> [(JsonFs UnitId, Import)]
importsToList (Imports m) = [(unit, i) | (unit, is) <- Map.toList m, i <- Set.toList is]

instance ToJSON Imports where
  toJSON (Imports m) = toJSON (toList <$> m)
  toEncoding (Imports m) = toEncoding (toList <$> m)

instance FromJSON Imports where
  parseJSON v = Imports . fmap Set.fromList <$> parseJSON v

-- | A unit that is mentioned in the imports field of the build plan. Includes
-- the package name, as GHC's @-dep-json@ writes a unit:
-- @{"unit-id": ..., "package-name": ...}@. Imports are by unit id, and a build
-- tool that knows packages by name can read the package name here.
data ImportUnit =
  ImportUnit {
    unitId :: JsonFs UnitId,
    package :: Text
  }
  deriving stock (Eq, Show)

instance ToJSON ImportUnit where
  toJSON ImportUnit {unitId, package} =
    object ["unit-id" .= unitId, "package-name" .= package]

  toEncoding ImportUnit {unitId, package} =
    pairs ("unit-id" .= unitId <> "package-name" .= package)

instance FromJSON ImportUnit where
  parseJSON =
    withObject "ImportUnit" \ o -> ImportUnit <$> o .: "unit-id" <*> o .: "package-name"
