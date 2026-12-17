{-# LANGUAGE PatternSynonyms #-}

--
-- Create build plan file for an example with multiple units which
-- has both intra-unit and inter-unit module dependencies
-- Check make mode and one-shot mode.
--
module BuildPlanTest.Test1 where

import Control.Monad.IO.Class (liftIO)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty)
import qualified Data.Set as Set
import Data.Set (Set)
import Data.String (fromString)
import GHC (DynFlags (..), Ghc, GhcMode (..), ModuleName, Target (..), getSession, mkModuleName)
import GHC.Data.FastString (fsLit)
import GHC.Driver.Env (HscEnv (..), hsc_units)
import GHC.Unit (UnitId, stringToUnitId)
import GHC.Unit.Info (PackageName (..))
import GHC.Unit.State (lookupPackageName)
import Hedgehog (TestT, evalMaybe, (===))
import Internal.BuildPlan (buildPlanForTargets)
import Internal.DynFlags (modifyActiveUnitFlags)
import Internal.Metadata (prepareMetadataSession)
import Internal.Session (sessionWithDebugLog, withDynFlags)
import Internal.State (newState, updateMakeStateVar)
import Internal.State.Make (insertUnitEnv, storeModuleGraph)
import Prelude hiding (log)
import System.FilePath ((</>))
import System.OsPath.Extra (takeFileName, toOsPath)
import Test.PackageDb (ModuleSpec (..), UnitSpec (..), createEmptyHomeUnitDb, moduleSpec)
import Test.Run (persistentSession, transientSession, unitTest, withTemp)
import Test.Target (dummyPath, fileUnitTargets, ghcOptions, pureUnitTargets)
import Test.Tasty (TestTree, testGroup)
import Types.Args (Args (..), BuildPlanField (..), buildPlanAll, emptyArgs)
import Types.BuildPlan (BuildPlan (..), BuildPlanJson (..), BuildPlanSchema (..))
import Types.CachedDeps (CachedModule (..), JsonFs (..))
import Types.Imports (Import (..), ImportLevel (..), ImportUnit (..), Imports, singleImport)
import Types.Settings (defaultSettings)

jmn :: String -> JsonFs ModuleName
jmn = JsonFs . mkModuleName

jui :: String -> JsonFs UnitId
jui = JsonFs . stringToUnitId

-- | A unit whose package name is its unit id.
unitNamed :: String -> ImportUnit
unitNamed name = ImportUnit {unitId = jui name, package = fromString name}

-- | The unit of the package @base@. Its unit id differs between compilers:
-- @base@ for a GHC that wires in @base@, and versioned, like
-- @base-4.22.0.0-491e@, for GHC 9.14, which wires in @ghc-internal@ instead.
baseUnit :: UnitId -> ImportUnit
baseUnit base = ImportUnit {unitId = JsonFs base, package = "base"}

-- | The unit id of @base@ in a session.
baseUnitId :: HscEnv -> TestT IO UnitId
baseUnitId hsc_env = evalMaybe (lookupPackageName (hsc_units hsc_env) (PackageName (fsLit "base")))

-- | Imports at the normal level, not from boot files, as units and module names.
normalImports :: [(UnitId, String)] -> Imports
normalImports =
  foldMap \ (unit, name) ->
    singleImport (JsonFs unit) Import {name = jmn name, level = NormalLevel, boot = False}

unit1 :: UnitId
unit1 = stringToUnitId "unit1"

unit2 :: UnitId
unit2 = stringToUnitId "unit2"

-- The order here is important due to a bug in GHC that's fixed in 9.14, though yet unclear which commit is responsible.
-- TODO: we should have a separate test for the case with boot modules.
-- NOTE: If U1M1 and U1M2 have cyclic deps and the boot module is specified first,
--       @U1M2@ will not get the dependency on @U1M1@.
unit1Modules :: NonEmpty ModuleSpec
unit1Modules =
  [
    moduleSpec "U1M1" [
      "module U1M1 where",
      "u1m1 :: Int",
      "u1m1 = 5"
    ],
    moduleSpec "U1M2" [
      "module U1M2 where",
      "import U1M1",
      "u1m2 :: Int",
      "u1m2 = u1m1 + 5"
    ]
  ]

unit2Modules :: NonEmpty ModuleSpec
unit2Modules =
  [
    moduleSpec "U2M1" ["module U2M1 where", "u2m1 :: Int", "u2m1 = 12"],
    moduleSpec "U2M2" [
      "module U2M2 where",
      "import U2M1",
      "import U1M2",
      "u2m2 :: Int",
      "u2m2 = u1m2 + u2m1 + 5"
    ]
  ]

unit1Spec :: UnitSpec
unit1Spec =
  UnitSpec {name = "unit1", deps = [], modules = unit1Modules}

unit2Spec :: UnitSpec
unit2Spec =
  UnitSpec {name = "unit2", deps = ["unit1"], modules = unit2Modules}

fields :: Set BuildPlanField
fields = Set.fromList (toList buildPlanAll)

writeDummies :: FilePath -> UnitSpec -> TestT IO ()
writeDummies tmp UnitSpec {modules} =
  liftIO $ for_ modules \ ModuleSpec {name, boot} ->
    writeFile (dummyPath tmp name boot) ""

expected1 :: UnitId -> BuildPlanSchema
expected1 base =
  BuildPlanSchema {
    exposed_modules = Just ["U1M1", "U1M2"],
    module_graph = Just [
      ("U1M1", []),
      ("U1M2", ["U1M1"])
    ],
    package_deps = Just [
      ("U1M1", [("base", [jmn "Prelude"])]),
      ("U1M2", [("base", [jmn "Prelude"])])
    ],
    project_deps = Just [
      ("U1M1", []),
      ("U1M2", [])
    ],
    toolchain_deps = Just [
      ("U1M1", [("base", [jmn "Prelude"])]),
      ("U1M2", [("base", [jmn "Prelude"])])
    ],
    th_modules = Just [],
    cache = Just [
      ("U1M1", CachedModule {source = toOsPath "U1M1.hs", flags = [], imports = imports1 "U1M1"}),
      ("U1M2", CachedModule {source = toOsPath "U1M2.hs", flags = [], imports = imports1 "U1M2"})
    ],
    imports = Just [("U1M1", imports1 "U1M1"), ("U1M2", imports1 "U1M2")],
    units = Just [baseUnit base, unitNamed "unit1"]
  }
  where
    imports1 :: String -> Imports
    imports1 = \case
      "U1M1" -> normalImports [(base, "Prelude")]
      _ -> normalImports [(base, "Prelude"), (unit1, "U1M1")]

expected2 :: UnitId -> Bool -> BuildPlanSchema
expected2 base oneshot =
  BuildPlanSchema {
    exposed_modules = Just ["U2M1", "U2M2"],
    module_graph = Just [
      ("U2M1", []),
      ("U2M2", ["U2M1"])
    ],
    package_deps = Just [
      ("U2M1", [("base", [jmn "Prelude"])]),
      ("U2M2", [
        ("base", [jmn "Prelude"]),
        ("unit1", [jmn "U1M2"])
      ])
    ],
    project_deps = Just [
      ("U2M1", []),
      ("U2M2", if oneshot then [] else [("unit1", [jmn "U1M2"])])
    ],
    toolchain_deps = Just [
      ("U2M1", [("base", [jmn "Prelude"])]),
      ("U2M2", [("base", [jmn "Prelude"])] <> if oneshot then [("unit1", [jmn "U1M2"])] else [])
    ],
    th_modules = Just [],
    cache = Just [
      ("U2M1", CachedModule {source = toOsPath "U2M1.hs", flags = [], imports = imports2 "U2M1"}),
      ("U2M2", CachedModule {source = toOsPath "U2M2.hs", flags = [], imports = imports2 "U2M2"})
    ],
    imports = Just [("U2M1", imports2 "U2M1"), ("U2M2", imports2 "U2M2")],
    units = Just [baseUnit base, unitNamed "unit1", unitNamed "unit2"]
  }
  where
    -- In one-shot mode, unit1 is outside the build, and its module comes from
    -- U2M2's own imports rather than from an edge, under the same unit.
    imports2 :: String -> Imports
    imports2 = \case
      "U2M1" -> normalImports [(base, "Prelude")]
      _ -> normalImports [(base, "Prelude"), (unit1, "U1M2"), (unit2, "U2M1")]

runBuildPlan :: NonEmpty Target -> Ghc (BuildPlan, HscEnv)
runBuildPlan targets = do
  modifyActiveUnitFlags \ d -> d {ghcMode = MkDepend}
  plan <- buildPlanForTargets fields mempty mempty (toList targets)
  hsc_env <- getSession
  pure (plan, hsc_env)

normalize :: BuildPlanJson -> BuildPlanSchema
normalize BuildPlanJson {schema} =
  schema {cache = fmap normalizeModule <$> schema.cache}
  where
    normalizeModule CachedModule {..} = CachedModule {source = takeFileName source, ..}

-- | Simulate build plan JSON generation for two units with dependencies to ensure that toolchain and project deps are
-- present in the result.
--
-- The first unit requires file backed targets because module lookup of external dependencies requires either source
-- files or interface files.
--
-- In between units, we store the module graph and unit env in the state to satisfy the @downsweep@ requirements.
test_buildPlan_make :: TestTree
test_buildPlan_make =
  withTemp "build-plan-make" \ tmpResource ->
    unitTest "build plan JSON with persistent state" do
      tmp <- liftIO tmpResource
      writeDummies tmp unit2Spec
      state <- liftIO $ newState defaultSettings
      base <- testUnit1 tmp state
      testUnit2 tmp state base
  where
    testUnit1 tmp state = do
      targets <- liftIO $ fileUnitTargets (tmp </> "src") unit1Spec
      (plan1, hsc_env1) <- persistentSession state (ghcOptions unit1 []) (runBuildPlan targets)
      base <- baseUnitId hsc_env1
      expected1 base === normalize plan1.json
      persist state plan1 hsc_env1
      pure base

    testUnit2 tmp state base = do
      (plan2, _) <- evalMaybe =<< liftIO do
        sessionWithDebugLog state (emptyArgs []) {ghcOptions = ghcOptions unit2 [(unit1, Nothing)]} \ env ->
          withDynFlags \ dflags _ -> do
            _ <- prepareMetadataSession env dflags
            runBuildPlan (pureUnitTargets tmp unit2Spec)
      expected2 base False === normalize plan2.json

    persist state plan hsc_env =
      liftIO do
        -- TODO: currently testing only incremental one here.
        let useIncrModGraph = True
        updateMakeStateVar state (storeModuleGraph useIncrModGraph plan.graph)
        updateMakeStateVar state (insertUnitEnv hsc_env)

-- | Like 'test_buildPlan_make', but simulates oneshot mode orchestration without persistent worker state.
-- Modules are exposed in a package DB file that we generate between units.
test_buildPlan_oneshot :: TestTree
test_buildPlan_oneshot =
  withTemp "build-plan-oneshot" \ tmpResource ->
    unitTest "build plan JSON with package DBs" do
      tmp <- liftIO tmpResource
      writeDummies tmp unit2Spec
      base <- testUnit1 tmp
      unit1Db <- setupDb tmp
      testUnit2 tmp unit1Db base
  where
    testUnit1 tmp = do
      targets <- liftIO $ fileUnitTargets (tmp </> "src") unit1Spec
      (plan1, hsc_env1) <- transientSession (ghcOptions unit1 []) (runBuildPlan targets)
      base <- baseUnitId hsc_env1
      expected1 base === normalize plan1.json
      pure base

    testUnit2 tmp unit1Db base = do
      (plan2, _) <-
        transientSession (ghcOptions unit2 [(unit1, Just unit1Db)]) (runBuildPlan (pureUnitTargets tmp unit2Spec))
      expected2 base True === normalize plan2.json

    setupDb tmp =
      liftIO $ createEmptyHomeUnitDb unit1Spec (tmp </> "unit1") ["U1M1", "U1M2"]

test_buildPlan :: TestTree
test_buildPlan =
  testGroup "build plan JSON" [
    test_buildPlan_make,
    test_buildPlan_oneshot
  ]
