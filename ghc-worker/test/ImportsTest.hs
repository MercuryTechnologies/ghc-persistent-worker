-- | Module's imports are read and written in the shape of GHC's @-dep-json@,
-- byte for byte as GHC writes them.
module ImportsTest (test_imports) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as LBS
import Data.Either (isLeft)
import Data.Foldable (for_)
import Data.String (fromString)
import GHC (ModuleName (..))
import GHC.Unit (UnitId (..))
import Hedgehog (assert, (===))
import Test.Run (unitTest)
import Test.Tasty (TestTree, testGroup)
import Types.Imports (
  Import (..),
  ImportLevel (..),
  ImportUnit (..),
  Imports,
  importsToList,
  singleImport,
  )

-- | The @imports@ of every module in the expected output of GHC master's test
-- @mkdepend_mhu01a@ (@testsuite/tests/driver/mkdepend@), three home units with
-- splice, quote and boot imports across them, verbatim.
ghcImports :: [LBS.ByteString]
ghcImports =
  [
    "{}",
    "{\"a\":[{\"module\":\"A.Base\",\"boot\":true}]}",
    "{\"a\":[\"Util\"]}",
    "{\"a\":[\"A.Base\"]}",
    "{\"a\":[{\"module\":\"A.Base\",\"level\":\"quote\"},"
      <> "{\"module\":\"A.TH\",\"level\":\"splice\"}],\"b\":[\"Util\"]}",
    "{\"a\":[\"A.Base\"],\"b\":[\"B.Splice\"]}",
    "{\"a\":[{\"module\":\"Util\",\"level\":\"splice\"}],"
      <> "\"b\":[\"B.Normal\",{\"module\":\"B.Splice\",\"level\":\"splice\"},"
      <> "{\"module\":\"Util\",\"level\":\"quote\"}]}"
  ]

imp :: String -> ImportLevel -> Bool -> Import
imp name level boot = Import {name = fromString name, level, boot}

test_imports :: TestTree
test_imports =
  testGroup "imports in the shape of -dep-json" [
    unitTest "reads and writes GHC's own output byte for byte" do
      for_ ghcImports \ json -> do
        let decoded = Aeson.eitherDecode @Imports json
        assert (not (isLeft decoded))
        fmap Aeson.encode decoded === Right json,

    unitTest "reads each entry as one edge" do
      imports <- either fail pure (Aeson.eitherDecode @Imports (last ghcImports))
      importsToList imports
        === [
          ("a", imp "Util" SpliceLevel False),
          ("b", imp "B.Normal" NormalLevel False),
          ("b", imp "B.Splice" SpliceLevel False),
          ("b", imp "Util" QuoteLevel False)
        ],

    unitTest "writes imports in GHC's order, whatever order they come in" do
      let imports =
            mconcat [
              singleImport "b" (imp "Util" QuoteLevel False),
              singleImport "a" (imp "Util" SpliceLevel True),
              singleImport "b" (imp "B.Normal" SpliceLevel False),
              singleImport "b" (imp "B.Normal" NormalLevel False),
              singleImport "a" (imp "Util" SpliceLevel True)
            ]
      Aeson.encode imports
        === "{\"a\":[{\"module\":\"Util\",\"level\":\"splice\",\"boot\":true}],"
        <> "\"b\":[\"B.Normal\",{\"module\":\"B.Normal\",\"level\":\"splice\"},"
        <> "{\"module\":\"Util\",\"level\":\"quote\"}]}",

    unitTest "reads defaults written out, and refuses an unknown level" do
      let written = "{\"a\":[{\"module\":\"M\",\"level\":\"normal\",\"boot\":false}]}"
      Aeson.eitherDecode @Imports written === Right (singleImport "a" (imp "M" NormalLevel False))
      let unknown = "{\"a\":[{\"module\":\"M\",\"level\":\"type\"}]}"
      assert (isLeft (Aeson.eitherDecode @Imports unknown)),

    unitTest "writes a unit as GHC does, with its package name" do
      let unit = ImportUnit {unitId = "text-2.1-abc", package = "text"}
      Aeson.encode unit === "{\"unit-id\":\"text-2.1-abc\",\"package-name\":\"text\"}"
      Aeson.eitherDecode (Aeson.encode unit) === Right unit
  ]
