module SpliceMetadataTest where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Hedgehog (TestT, (===))
import Test.BuildSystem (mkBuildSystem)
import Test.Bytecode (enableLazyByteCode)
import Test.Data.BuildSystem (BuildResult (..), BuildSystem (..))
import Test.Data.Env (SessionEnv (..), TestEnv (..))
import Test.Data.Project (
  BuildModule (..),
  BuildTask,
  GenUnit (..),
  InitialProject (..),
  ModuleKey (..),
  ModuleSource (..),
  TaskKey (..),
  )
import Test.Data.ProjectBuild (ProjectBuild (..), RebuildSet (..), ResumePlan (..), scheduleKeys)
import Test.Env (newResumeSessionEnv, newSessionEnv, withTestEnv)
import Test.Gen.ProjectBuild (metaTask, moduleTask, sortSchedule)
import Test.ProjectBuild.Property (assertNoFailures)
import Test.Resume (executeResumeBuild, setupResumeBuild)
import Test.Run (unitTest)
import Test.Source (writeProjectSources)
import Test.Tasty (TestTree)

-- | The module that the splice needs. It is built once and comes from the
-- cache in the resume build.
module_1_0 :: BuildModule
module_1_0 =
  BuildModule {
    key = ModuleKey {unit = 1, number = 0, errorVariant = Nothing},
    deps = mempty,
    th = False,
    bindings = 1,
    extDeps = mempty
  }

-- | A second module of the unit. Its imports change for the resume build, so
-- the metadata step of the unit runs again.
module_1_1 :: BuildModule
module_1_1 =
  BuildModule {
    key = ModuleKey {unit = 1, number = 1, errorVariant = Nothing},
    deps = mempty,
    th = False,
    bindings = 1,
    extDeps = mempty
  }

module_1_1_resume :: BuildModule
module_1_1_resume = module_1_1 {deps = Set.singleton module_1_0.key}

-- | The module with the splice, in a unit of its own.
module_2_0 :: BuildModule
module_2_0 =
  BuildModule {
    key = ModuleKey {unit = 2, number = 0, errorVariant = Nothing},
    deps = Set.singleton module_1_0.key,
    th = True,
    bindings = 1,
    extDeps = mempty
  }

unit1 :: GenUnit BuildModule
unit1 = GenUnit {key = 1, depUnits = mempty, modules = [module_1_0, module_1_1]}

unit1Resume :: GenUnit BuildModule
unit1Resume = unit1 {modules = [module_1_0, module_1_1_resume]}

unit2 :: GenUnit BuildModule
unit2 = GenUnit {key = 2, depUnits = Set.singleton 1, modules = [module_2_0]}

source :: BuildModule -> ModuleSource
source BuildModule {deps, th, bindings, extDeps} =
  ModuleSource {deps = Set.toList deps, th, bindings, extDeps}

initial :: InitialProject
initial =
  InitialProject {
    modules = mods,
    modulesSuccess = mods,
    modulesError = mempty,
    unitCount = 2,
    moduleCount = 3
  }
  where
    mods = Map.fromList [(m.key, source m) | m <- [module_1_0, module_1_1, module_2_0]]

-- | Initial build: both units' metadata and unit 1's modules, no compile
-- task for the module with the splice.
initialTasks :: [BuildTask]
initialTasks =
  [
    metaTask unit1 unit1.depUnits,
    moduleTask unit1 module_1_0,
    moduleTask unit1 module_1_1,
    metaTask unit2 unit2.depUnits
  ]

-- | Resume build: all tasks, with the new import in unit 1.
resumeTasks :: [BuildTask]
resumeTasks =
  [
    metaTask unit1Resume unit1Resume.depUnits,
    moduleTask unit1Resume module_1_0,
    moduleTask unit1Resume module_1_1_resume,
    metaTask unit2 unit2.depUnits,
    moduleTask unit2 module_2_0
  ]

-- | The resume build runs three tasks: the metadata step of unit 1, the
-- compile of its changed module, and the compile of the module with the
-- splice. The last one has all its dependencies in the cache, so it starts
-- next to the metadata step.
build :: ProjectBuild
build =
  ProjectBuild {
    initial = initial,
    schedule = fst (sortSchedule initialTasks),
    resumePlan = ResumePlan {
      fixErrors = False,
      moduleMutations = mempty,
      depMutations = Map.singleton changed (Set.singleton needed, [needed]),
      rebuild = RebuildSet {
        moduleKeys = Set.singleton changed,
        allAffectedKeys = Set.fromList [TaskCompile changed, TaskMeta unit1.key],
        hasChanges = True
      }
    },
    resumeSchedule = resumeSchedule',
    allKeys = scheduleKeys resumeSchedule'
  }
  where
    resumeSchedule' = fst (sortSchedule resumeTasks)
    changed = module_1_1.key
    needed = module_1_0.key

-- | A splice needs a cached module of another unit while the metadata step
-- of that unit runs again.
--
-- The session of the compile restores the unit from the cache with a home
-- package table of its own, and the metadata step puts another one in the
-- worker state. Bytecode that the linker loads lazily has to reach the
-- session's table. When it reached the state's only, GHCs with bytecode files
-- panicked with @expectJust@ in @GHC.Linker.Deps@.
--
-- The two tasks race, so one round does not always reach the case. A failure
-- of this test is never spurious.
testSpliceNextToMetadata :: TestEnv -> TestT IO ()
testSpliceNextToMetadata testEnv = do
  sessionEnv <- liftIO (newSessionEnv (enableLazyByteCode testEnv))
  let buildSys = mkBuildSystem 6 sessionEnv

  initialResult <- liftIO do
    writeProjectSources sessionEnv.sourceDir build.initial.modules
    buildSys.runInitialBuild build.schedule
  assertNoFailures "initial" initialResult

  cachedSchedule <- liftIO $ setupResumeBuild buildSys sessionEnv build initialResult
  resumeEnv <- liftIO $ newResumeSessionEnv sessionEnv

  resumeResult <- liftIO $ executeResumeBuild buildSys resumeEnv build initialResult cachedSchedule
  -- Compared as a whole, so that a failure shows GHC's message.
  resumeResult.failures === Map.empty

test_spliceNextToMetadata :: TestTree
test_spliceNextToMetadata =
  withTestEnv \ getTestEnv ->
    unitTest "resume build with a splice next to a metadata step" do
      env <- liftIO getTestEnv
      testSpliceNextToMetadata env
