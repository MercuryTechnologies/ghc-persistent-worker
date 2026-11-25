{-# LANGUAGE CPP #-}

module Main where
 
import qualified BuildPlanTest.Test1 (test_buildPlan)
import qualified BuildPlanTest.Test2 (test_buildPlan)
import BuildThTest (test_buildTh)
import ExtraLibsTest (test_extraLibs)
#if defined(LINKABLES) && !defined(GBC)
import ByteCodeCacheTest (test_evictBySize, test_touchNoEviction)
#endif
import CacheUnitsTest (test_cacheUnits)
import DepFilesTest (test_depFiles)
import EventClientsTest (test_eventClients)
import ExtUnitResumeTest (test_extUnitResume)
import LevelResumeTest (test_levelResume)
import LogEventsTest (test_logEvents)
import FlagParserTest (test_parseBuckArgs)
import ImportsTest (test_imports)
import InterfacePathTest (test_interfacePath)
import ModuleGraphIncrTest (test_moduleGraphIncr)
import ProjectBuildTest (test_projectBuild)
import Resource.BasicTest (test_resources)
import ScheduleTest (test_sortScheduleOrder)
import SettingsTest (test_settings)
import System.IO (hSetEncoding, stderr, stdout, utf8)
import Test.Data.Env (testConfigOptions)
import Test.Tasty (
  DependencyType (AllFinish),
  TestTree,
  after,
  defaultIngredients,
  defaultMainWithIngredients,
  dependentTestGroup,
  includingOptions,
  )

-- | Some tests require our GHC patches.
fullTest :: Bool

#if defined(MWB)

fullTest = True

#else

fullTest = False

#endif

-- | The bytecode cache is only populated when GHC provides the @hsc_linkables@ hook.
-- With GBC, the link dependencies don't carry bytecode, so the cache isn't tracked yet.
byteCodeCacheTests :: [TestTree]

#if defined(LINKABLES) && !defined(GBC)

byteCodeCacheTests = [test_touchNoEviction, test_evictBySize]

#else

byteCodeCacheTests = []

#endif

testsGeneral :: [TestTree]
testsGeneral =
  [
    test_parseBuckArgs,
    test_settings,
    test_logEvents,
    test_eventClients,
    test_depFiles,
    test_cacheUnits,
    test_imports,
    test_interfacePath,
    test_moduleGraphIncr,
    test_sortScheduleOrder,
    test_projectBuild,
    test_buildTh,
    test_extUnitResume,
    test_levelResume,
    test_extraLibs
  ]
  <>
  byteCodeCacheTests
  <>
  if fullTest then [
    BuildPlanTest.Test1.test_buildPlan,
    BuildPlanTest.Test2.test_buildPlan
  ] else []

tests :: TestTree
tests =
  dependentTestGroup "all" AllFinish [
    test_resources,
    afterResources (dependentTestGroup "general" AllFinish testsGeneral)
  ]
  where
    -- tasty 1.5 has @sequentialTestGroup@, but the current Nix env has 1.4, so we'll make do with this for now.
    afterResources = after AllFinish "resources"

main :: IO ()
main = do
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  defaultMainWithIngredients (includingOptions testConfigOptions : defaultIngredients) tests
