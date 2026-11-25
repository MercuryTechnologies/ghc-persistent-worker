-- | The build plan's cache records each module's imports, one per edge of its
-- node, with their levels, and reads the modules of a unit built without the
-- worker as imports at the normal level.
module CacheUnitsTest (test_cacheUnits) where

import qualified Data.Aeson as Aeson
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import GHC (ModuleName (..))
import GHC.Unit.Types (UnitId (..))
import Hedgehog (assert, (===))
import Internal.BuildPlan.Json (fieldCache)
import System.OsPath.Extra (toOsPath)
import Test.Run (unitTest)
import Test.Tasty (TestTree, testGroup)
import Types.BuildPlan (BuildPlanModule (..), Preprocessor (..))
import Types.CachedDeps (CachedModule (..), JsonFs (..), LegacyModule, legacyCachedModule)
import Types.Imports (Import (..), ImportLevel (..), Imports, singleImport)

planModule :: String -> BuildPlanModule
planModule source =
  BuildPlanModule {
    source = toOsPath source,
    sources = [],
    boot = False,
    modules = [],
    modulesBoot = [],
    packages = [],
    thEnabled = False,
    preprocessor = Preprocessor Nothing,
    flags = []
  }

imp :: JsonFs UnitId -> JsonFs ModuleName -> ImportLevel -> Imports
imp unit name level = singleImport unit Import {name, level, boot = False}

test_cacheUnits :: TestTree
test_cacheUnits =
  testGroup "imports in the cache" [
    unitTest "records each module's imports" do
      let imports = imp "q" "Q" NormalLevel <> imp "p" "P" SpliceLevel
          cache =
            fieldCache
              (Map.fromList [("A", imports)])
              (Map.fromList [("A", planModule "A.hs"), ("B", planModule "B.hs")])
      ((.imports) <$> Map.lookup "A" cache) === Just imports
      ((.imports) <$> Map.lookup "B" cache) === Just mempty,

    unitTest "does not conflate imports of different import levels" do
      let imports =
            mconcat [
              imp "u" "Both" NormalLevel,
              imp "u" "Both" SpliceLevel,
              imp "u" "Quoted" QuoteLevel,
              imp "base" "Prelude" NormalLevel,
              imp "th" "Language.Haskell.TH" SpliceLevel,
              imp "th" "Language.Haskell.TH" QuoteLevel
            ]
          entry = CachedModule {source = toOsPath "A.hs", flags = [], imports}
      Aeson.eitherDecode (Aeson.encode entry) === Right entry,

    unitTest "refuses an entry without imports" do
      let written = "{\"source\": \"A.hs\", \"modules\": [], \"packages\": []}"
          decoded = Aeson.eitherDecode @CachedModule written
      assert (isLeft decoded),

    unitTest "reads a module of a unit built without the worker as normal imports" do
      let legacy =
            "{\"sources\": [\"A.hs\"], \"modules\": [\"B\"], "
              <> "\"packages\": [{\"name\": \"p\", \"modules\": [\"P\"]}]}"
          decoded = legacyCachedModule "u" <$> Aeson.eitherDecode @LegacyModule legacy
      fmap (.imports) decoded === Right (imp "u" "B" NormalLevel <> imp "p" "P" NormalLevel)
  ]
