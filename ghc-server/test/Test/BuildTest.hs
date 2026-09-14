{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
-- | End-to-end tests for the standalone GHC server build pipeline.
--
-- Synthetic multi-unit projects are created in temporary directories and built under various
-- scheduling scenarios.
module Test.BuildTest where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (cancel)
import GhcWorker.EventClients (defaultEventQueueCapacity, newEventClients)
import Control.Concurrent.MVar (MVar, newMVar, readMVar)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as LBS
import Data.Char (toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isSuffixOf, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import GHC (mkModuleName, moduleNameString)
import GHC.Stack (HasCallStack, withFrozenCallStack)
import GHC.Unit.Home.Graph (HomeUnitEnv (..), unitEnv_lookup)
import GHC.Unit.Home.PackageTable (lookupHpt)
import GHC.Unit.Types (stringToUnit, toUnitId)
import GhcServer.Build (
  Build (..),
  BuildResult (..),
  awaitBuild,
  newBuild,
  newBuildState,
  runBuild,
  scheduleBatch,
  stopBuild,
  )
import GhcServer.Build.Execute (executeModuleTask)
import GhcServer.Build.Schedule (TaskKey (..), emptyBuildExt)
import GhcServer.Cache (cacheExists)
import GhcServer.Data.BuildEnv (BuildEnv (..))
import GhcServer.Data.BuildEvent (BuildEvent (..), BuildEvents, newBuildEvents, readEvents)
import GhcServer.Data.Request (ScheduleRequest (..), UnitRequest (..))
import GhcServer.Data.Unit (ClientModule (..), Project (..), Unit (..), UnitCache (..))
import GhcServer.Data.UnitConfig (UnitConfig (..))
import GhcServer.Grpc (triggerTask)
import GhcServer.Log (newLogger)
import GhcServer.Project (discoverProject)
import Hedgehog (TestT, annotate, assert, diff, property, test, withTests, (===))
import Prelude hiding (log)
import System.Directory (createDirectoryIfMissing, listDirectory, removeFile, removePathForcibly)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)
import System.OsPath (OsPath)
import System.OsPath.Extra (toOsPath)
import System.Timeout (timeout)
import Test.Data.Scheduler (SchedulerDecision (..), TaskResult (..))
import Test.Tasty (DependencyType (..), TestName, TestTree, dependentTestGroup, withResource)
import Test.Tasty.Hedgehog (testProperty)
import Types.Api qualified as Api
import Types.Api (RequestId (..), TaskTrigger (..), UnitName (..))
import Types.Args (emptyArgs)
import Types.State (WorkerState (..))
import Types.Settings (defaultSettings)
import Types.State.Make (MakeState (..))

-- ---------------------------------------------------------------------------
-- Low-level helpers
-- ---------------------------------------------------------------------------

acquireTemp :: FilePath -> IO FilePath
acquireTemp name = do
  tmpBase <- getCanonicalTemporaryDirectory
  createTempDirectory tmpBase name

-- | Use a temp dir for a Tasty test.
-- We use this instead of @withSystemTempDirectory@ because 'TestT' doesn't have 'MonadMask'.
withTemp :: FilePath -> (IO FilePath -> TestTree) -> TestTree
withTemp name =
  withResource (acquireTemp name) removePathForcibly

writeProjectFile :: FilePath -> FilePath -> String -> IO ()
writeProjectFile base rel content =
  writeFile (base ++ "/" ++ rel) content

writeUnitConfig :: FilePath -> FilePath -> UnitConfig -> IO ()
writeUnitConfig base unitDir config =
  LBS.writeFile (base ++ "/" ++ unitDir ++ "/unit.json") (encode config)

baseGhcArgs :: [String]
baseGhcArgs = []

-- ---------------------------------------------------------------------------
-- Test environment
-- ---------------------------------------------------------------------------

-- | Discovered project environment, created once per test.
data TestProject =
  TestProject {
    root :: FilePath,
    rootOs :: OsPath,
    project :: Project,
    outputDir :: OsPath,
    tmpDir :: OsPath
  }

acquireProject :: IO FilePath -> IO TestProject
acquireProject acquireRoot = do
  root <- acquireRoot
  let
    rootOs = toOsPath root
    outputDir = toOsPath (root ++ "/output")
    tmpDir = toOsPath (root ++ "/tmp")
  project <- discoverProject rootOs outputDir tmpDir
  pure TestProject {root, rootOs, project, outputDir, tmpDir}

newBuildEnv :: TestProject -> MVar WorkerState -> IO (BuildEnv, BuildEvents)
newBuildEnv tp stateVar = do
  log <- newLogger False
  events <- newBuildEvents
  extDepsDb <- newMVar Nothing
  diffVar <- newMVar Map.empty
  requestIdCounter <- newIORef 0
  pure (BuildEnv {
    baseArgs = emptyArgs Map.empty,
    projectRoot = tp.rootOs,
    outputDir = tp.outputDir,
    tmpDir = tp.tmpDir,
    stateVar,
    project = tp.project,
    log,
    events,
    instrChan = Nothing,
    extDepsDb,
    diff = diffVar,
    requestIdCounter
  }, events)

-- ---------------------------------------------------------------------------
-- Build operations (MonadIO)
-- ---------------------------------------------------------------------------

type Steps = [(UnitName, UnitRequest)]

-- | Per-task timeout for tests in seconds.
testTaskTimeout :: Int
testTaskTimeout = 3

-- | Overall build timeout for tests in microseconds.
testBuildTimeoutUs :: Int
testBuildTimeoutUs = 10 * 1_000_000

-- | Fail the test if the build does not complete within 'testBuildTimeoutUs'.
timedBuild :: IO a -> IO a
timedBuild action =
  timeout testBuildTimeoutUs action >>= \ case
    Just a  -> pure a
    Nothing -> fail ("Build deadlocked (timed out after " ++ show (testBuildTimeoutUs `div` 1_000_000) ++ "s)")

-- | Run a fresh build with the given steps and explicit @recompile@\/@rebuild@ flags.
runFreshWith :: MonadIO m => Bool -> Bool -> TestProject -> Steps -> m (BuildResult, [BuildEvent])
runFreshWith recompile rebuild tp steps = liftIO $ timedBuild do
  stateVar <- newBuildState defaultSettings
  (env, events) <- newBuildEnv tp stateVar
  result <- runBuild 4 testTaskTimeout env ScheduleRequest {steps, recompile, rebuild}
  evs <- readEvents events
  pure (result, evs)

-- | Run a fresh build with the given schedule steps.
runFresh :: MonadIO m => TestProject -> Steps -> m (BuildResult, [BuildEvent])
runFresh = runFreshWith False False

-- | Run a fresh build with @--recompile@ semantics, which forces explicitly named units stale.
runFreshRecompile :: MonadIO m => TestProject -> Steps -> m (BuildResult, [BuildEvent])
runFreshRecompile = runFreshWith True False

-- | Run a fresh build with empty request (build everything).
runFreshAll :: MonadIO m => TestProject -> m (BuildResult, [BuildEvent])
runFreshAll tp =
  runFresh tp []

-- | 'stopBuild' wrapped with 'timedBuild'.
timedStop :: Build -> IO BuildResult
timedStop cb = timedBuild (stopBuild cb)

-- | Create a new 'Build' for multi-batch tests.
--
-- Every scheduler decision is accumulated into the returned 'IORef', newest first.
newTestBuild :: MonadIO m => TestProject -> m (Build, BuildEvents, IORef [SchedulerDecision TaskKey])
newTestBuild tp = liftIO do
  stateVar <- newBuildState defaultSettings
  (env, events) <- newBuildEnv tp stateVar
  decisionsRef <- newIORef []
  cb <- newBuild (\ decision -> atomicModifyIORef' decisionsRef \ ds -> (decision : ds, ())) 4 testTaskTimeout env
  pure (cb, events, decisionsRef)

-- | Read a decision log in chronological order.
buildDecisions :: IORef [SchedulerDecision TaskKey] -> IO [SchedulerDecision TaskKey]
buildDecisions = fmap reverse . readIORef

-- | Run a fresh build with @maxJobs=1@ and return both the result and recorded events.
runFreshWithEvents :: MonadIO m => TestProject -> Steps -> m (BuildResult, [BuildEvent])
runFreshWithEvents = runFreshWithEvents' False False

-- | 'runFreshWithEvents' with explicit @recompile@\/@rebuild@ flags.
runFreshWithEvents' :: MonadIO m => Bool -> Bool -> TestProject -> Steps -> m (BuildResult, [BuildEvent])
runFreshWithEvents' recompile rebuild tp steps = liftIO $ timedBuild do
  stateVar <- newBuildState defaultSettings
  (env, events) <- newBuildEnv tp stateVar
  result <- runBuild 1 testTaskTimeout env ScheduleRequest {steps, recompile, rebuild}
  evs <- readEvents events
  pure (result, evs)

-- | Run a fresh build and return the 'WorkerState' MVar alongside the result and events.
runFreshWithState :: MonadIO m => TestProject -> Steps -> m (BuildResult, [BuildEvent], MVar WorkerState)
runFreshWithState = runFreshWithState' False False

-- | 'runFreshWithState' with explicit @recompile@\/@rebuild@ flags.
runFreshWithState' :: MonadIO m => Bool -> Bool -> TestProject -> Steps -> m (BuildResult, [BuildEvent], MVar WorkerState)
runFreshWithState' recompile rebuild tp steps = liftIO $ timedBuild do
  stateVar <- newBuildState defaultSettings
  (env, events) <- newBuildEnv tp stateVar
  result <- runBuild 1 testTaskTimeout env ScheduleRequest {steps, recompile, rebuild}
  evs <- readEvents events
  pure (result, evs, stateVar)

deleteUnitCache :: MonadIO m => TestProject -> String -> m ()
deleteUnitCache tp name = liftIO do
  removePathForcibly (tp.root ++ "/cache/" ++ name)

-- | Delete per-module @.dyn_hi@ interface files for a unit, leaving the metadata cache
-- and object files intact.
deleteModuleHiFiles :: MonadIO m => TestProject -> String -> m ()
deleteModuleHiFiles tp name = liftIO do
  let outputUnitDir = tp.root ++ "/output/" ++ name
  entries <- listDirectory outputUnitDir
  mapM_ removeFile [outputUnitDir ++ "/" ++ e | e <- entries, ".dyn_hi" `isSuffixOf` e]

-- ---------------------------------------------------------------------------
-- Event extraction
-- ---------------------------------------------------------------------------

-- | Extract unit names for which metadata ran.
eventMetadata :: [BuildEvent] -> [String]
eventMetadata events =
  sort [Text.unpack name.text | MetadataRan name <- events]

-- | Extract "unit:module" strings for compiled modules.
eventCompiled :: [BuildEvent] -> [String]
eventCompiled events =
  sort [Text.unpack name.text ++ ":" ++ moduleNameString modName | ModuleCompiled name modName <- events]

-- | Extract unit names that had at least one module compiled.
eventCompiledUnits :: [BuildEvent] -> [String]
eventCompiledUnits events =
  sort $ Set.toList $ Set.fromList [Text.unpack name.text | ModuleCompiled name _ <- events]

-- ---------------------------------------------------------------------------
-- Scheduler decisions
-- ---------------------------------------------------------------------------

-- | Split the scheduler's decision log into per-generation segments, in order.
--
-- Each segment starts at the marker that the scheduler records when it accepts a request.
decisionGenerations :: [SchedulerDecision TaskKey] -> [[SchedulerDecision TaskKey]]
decisionGenerations =
  drop 1 . foldr step [[]]
  where
    step d@(DecisionGeneration _) (seg : segs) = [] : (d : seg) : segs
    step d (seg : segs) = (d : seg) : segs
    step _ [] = []

-- | The decisions of the @n@-th batch, counting from 1.
decisionBatch :: Int -> [SchedulerDecision TaskKey] -> [SchedulerDecision TaskKey]
decisionBatch n decisions =
  case drop (n - 1) (decisionGenerations decisions) of
    seg : _ -> seg
    [] -> []

-- | \"unit:module\" strings of the compile tasks the scheduler activated.
decisionActivated :: [SchedulerDecision TaskKey] -> [String]
decisionActivated decisions =
  distinct [Text.unpack name.text ++ ":" ++ moduleNameString modName | DecisionActivated (ResolvedModule name modName) _ <- decisions]

-- | \"unit:module\" strings of the compile tasks that were not activated because
-- their resolution was not newer than their last completion.
decisionUpToDate :: [SchedulerDecision TaskKey] -> [String]
decisionUpToDate decisions =
  distinct [Text.unpack name.text ++ ":" ++ moduleNameString modName | DecisionUpToDate (ResolvedModule name modName) _ _ <- decisions]

-- | \"unit:module\" strings of the compile tasks that were deduped against an in-flight run.
decisionDeduped :: [SchedulerDecision TaskKey] -> [String]
decisionDeduped decisions =
  distinct [Text.unpack name.text ++ ":" ++ moduleNameString modName | DecisionDeduped (ResolvedModule name modName) _ <- decisions]

-- | \"unit:module\" strings of the compile tasks that were judged up to date and never activated
-- during the batch.
--
-- A module can be judged up to date early in a batch and be activated later.
decisionSkipped :: [SchedulerDecision TaskKey] -> [String]
decisionSkipped decisions =
  filter (`notElem` decisionActivated decisions) (decisionUpToDate decisions)

distinct :: Ord a => [a] -> [a]
distinct = Set.toAscList . Set.fromList

-- ---------------------------------------------------------------------------
-- Assertions
-- ---------------------------------------------------------------------------

prettyBuildResult :: String -> BuildResult -> String
prettyBuildResult label result =
  unlines $
    [label ++ ":",
     "  success: " ++ show result.success,
     "  metadata errors:"]
    ++ ["    " ++ Text.unpack u.text ++ ": " ++ msg | (u, msg) <- result.metadataErrors]
    ++ ["  compile errors:"]
    ++ ["    " ++ Text.unpack u.text ++ ":" ++ show modName ++ ": " ++ msg | (u, modName, msg) <- result.compileErrors]

assertSuccess :: HasCallStack => String -> BuildResult -> TestT IO ()
assertSuccess label result =
  withFrozenCallStack do
    annotate (prettyBuildResult label result)
    assert result.success

assertHasMetadata :: HasCallStack => String -> [BuildEvent] -> TestT IO ()
assertHasMetadata unitName events =
  withFrozenCallStack do
    diff unitName elem (eventMetadata events)

assertNoMetadata :: HasCallStack => String -> [BuildEvent] -> TestT IO ()
assertNoMetadata unitName events =
  withFrozenCallStack do
    diff unitName notElem (eventMetadata events)

assertHasCompiled :: HasCallStack => String -> [BuildEvent] -> TestT IO ()
assertHasCompiled unitName events =
  withFrozenCallStack do
    diff unitName elem (eventCompiledUnits events)

assertNoCompiled :: HasCallStack => String -> [BuildEvent] -> TestT IO ()
assertNoCompiled unitName events =
  withFrozenCallStack do
    diff unitName notElem (eventCompiledUnits events)

assertCacheExists :: HasCallStack => TestProject -> String -> TestT IO ()
assertCacheExists tp name =
  withFrozenCallStack do
    exists <- liftIO (cacheExists (unitCache tp.project (UnitName (Text.pack name))))
    assert exists

unitCache :: Project -> UnitName -> UnitCache
unitCache project name =
  case Map.lookup name project.units of
    Just unit -> unit.cache
    Nothing -> error ("Unit not found: " ++ Text.unpack name.text)

-- | Look up a module in a specific unit's HPT from the 'WorkerState'.
lookupHptModule :: MVar WorkerState -> String -> String -> IO Bool
lookupHptModule stateVar unitStr modStr = do
  state <- readMVar stateVar
  let uid = toUnitId (stringToUnit unitStr)
      hue = unitEnv_lookup uid state.make.hug
      hpt = homeUnitEnv_hpt hue
      modName = mkModuleName modStr
  maybe False (const True) <$> lookupHpt hpt modName

-- | Assert that a module is present in a unit's HPT in the 'WorkerState'.
assertHptHasModule :: HasCallStack => MVar WorkerState -> String -> String -> TestT IO ()
assertHptHasModule stateVar unitStr modStr =
  withFrozenCallStack do
    present <- liftIO (lookupHptModule stateVar unitStr modStr)
    annotate ("Expected module " ++ modStr ++ " in unit " ++ unitStr ++ " HPT")
    assert present

-- ---------------------------------------------------------------------------
-- Project-scoped test combinators
-- ---------------------------------------------------------------------------

-- | Run a test with the small 2-unit project.
smallTest :: TestName -> (TestProject -> TestT IO ()) -> TestTree
smallTest =
  projectTest "ghc-server-small" createSmallProject

-- | Run a test with the 4-unit project.
largeTest :: TestName -> (TestProject -> TestT IO ()) -> TestTree
largeTest =
  projectTest "ghc-server-large" createLargeProject

-- | Run a test with the 3-unit chain project.
chainTest :: TestName -> (TestProject -> TestT IO ()) -> TestTree
chainTest =
  projectTest "ghc-server-chain" createChainProject

-- | Run a test with the intra-dep project.
intraDepTest :: TestName -> (TestProject -> TestT IO ()) -> TestTree
intraDepTest =
  projectTest "ghc-server-intradep" createIntraDepProject

projectTest :: FilePath -> (FilePath -> IO ()) -> TestName -> (TestProject -> TestT IO ()) -> TestTree
projectTest dirName create name body =
  withTemp dirName \ acquire ->
    testProperty name $ withTests 1 $ property $ test do
      tp <- liftIO do
        root <- acquire
        create root
        acquireProject (pure root)
      body tp

-- ---------------------------------------------------------------------------
-- Two-unit project: unit0 (leaf) \u2192 unit1 (depends on unit0)
-- ---------------------------------------------------------------------------

createSmallProject :: FilePath -> IO ()
createSmallProject root = do
  createDirectoryIfMissing True (root ++ "/unit0")
  createDirectoryIfMissing True (root ++ "/unit1")

  writeUnitConfig root "unit0" UnitConfig {deps = [], args = baseGhcArgs}
  writeProjectFile root "unit0/A.hs" $ unlines
    [ "module A where"
    , ""
    , "hello :: String"
    , "hello = \"hello from unit0\""
    ]

  writeUnitConfig root "unit1" UnitConfig {deps = ["unit0"], args = baseGhcArgs}
  writeProjectFile root "unit1/B.hs" $ unlines
    [ "module B where"
    , ""
    , "import A (hello)"
    , ""
    , "greeting :: String"
    , "greeting = hello ++ \" world\""
    ]

-- ---------------------------------------------------------------------------
-- Four-unit project: unit0 (leaf), unit1/unit2 (dep on unit0),
-- unit3 (dep on unit1 + unit2).
-- Four modules each.
-- ---------------------------------------------------------------------------

createLargeProject :: FilePath -> IO ()
createLargeProject root = do
  writeUnit "unit0" [] \ u -> do
    writeModule u "A0" [] "a0 = \"a0\""
    writeModule u "B0" [] "b0 = \"b0\""
    writeModule u "C0" [] "c0 = \"c0\""
    writeModule u "D0" [] "d0 = \"d0\""

  writeUnit "unit1" ["unit0"] \ u -> do
    writeModule u "A1" ["A0"] "a1 = a0 ++ \"_a1\""
    writeModule u "B1" [] "b1 = \"b1\""
    writeModule u "C1" [] "c1 = \"c1\""
    writeModule u "D1" [] "d1 = \"d1\""

  writeUnit "unit2" ["unit0"] \ u -> do
    writeModule u "A2" ["B0"] "a2 = b0 ++ \"_a2\""
    writeModule u "B2" [] "b2 = \"b2\""
    writeModule u "C2" [] "c2 = \"c2\""
    writeModule u "D2" [] "d2 = \"d2\""

  writeUnit "unit3" ["unit1", "unit2"] \ u -> do
    writeModule u "A3" ["A1"] "a3 = a1 ++ \"_a3\""
    writeModule u "B3" ["A2"] "b3 = a2 ++ \"_b3\""
    writeModule u "C3" [] "c3 = \"c3\""
    writeModule u "D3" [] "d3 = \"d3\""
  where
    writeUnit name deps body = do
      let dir = root ++ "/" ++ name
      createDirectoryIfMissing True dir
      writeUnitConfig root name UnitConfig {deps, args = baseGhcArgs}
      body name

    writeModule unitName modName imports body =
      writeProjectFile root (unitName ++ "/" ++ modName ++ ".hs") $ unlines $
        ["module " ++ modName ++ " where"]
        ++ ["import " ++ imp ++ " (" ++ lcFirst imp ++ ")" | imp <- imports]
        ++ ["", lcFirst modName ++ " :: String", body]

    lcFirst (c : cs) = toLower c : cs
    lcFirst [] = []

-- ---------------------------------------------------------------------------
-- Three-unit chain: unit0 -> unit1 -> unit2 (leaf)
-- Each unit has 2 modules. unit0 imports from unit1, unit1 imports from unit2.
-- ---------------------------------------------------------------------------

createChainProject :: FilePath -> IO ()
createChainProject root = do
  writeUnit "unit2" [] \ u -> do
    writeModule u "A2" [] "a2 = \"a2\""
    writeModule u "B2" [] "b2 = \"b2\""

  writeUnit "unit1" ["unit2"] \ u -> do
    writeModule u "A1" ["A2"] "a1 = a2 ++ \"_a1\""
    writeModule u "B1" [] "b1 = \"b1\""

  writeUnit "unit0" ["unit1"] \ u -> do
    writeModule u "A0" ["A1"] "a0 = a1 ++ \"_a0\""
    writeModule u "B0" [] "b0 = \"b0\""
  where
    writeUnit name deps body = do
      let dir = root ++ "/" ++ name
      createDirectoryIfMissing True dir
      writeUnitConfig root name UnitConfig {deps, args = baseGhcArgs}
      body name

    writeModule unitName modName imports body =
      writeProjectFile root (unitName ++ "/" ++ modName ++ ".hs") $ unlines $
        ["module " ++ modName ++ " where"]
        ++ ["import " ++ imp ++ " (" ++ lcFirst imp ++ ")" | imp <- imports]
        ++ ["", lcFirst modName ++ " :: String", body]

    lcFirst (c : cs) = toLower c : cs
    lcFirst [] = []

-- ---------------------------------------------------------------------------
-- Intra-dep project: unit0 (U0M0), unit1 -> unit0 (U1M0, U1M1 -> [U1M0, U0M0])
-- ---------------------------------------------------------------------------

createIntraDepProject :: FilePath -> IO ()
createIntraDepProject root = do
  createDirectoryIfMissing True (root ++ "/unit0")
  writeUnitConfig root "unit0" UnitConfig {deps = [], args = baseGhcArgs}
  writeProjectFile root "unit0/U0M0.hs" $ unlines
    [ "module U0M0 where"
    , ""
    , "u0m0 :: String"
    , "u0m0 = \"u0m0\""
    ]

  createDirectoryIfMissing True (root ++ "/unit1")
  writeUnitConfig root "unit1" UnitConfig {deps = ["unit0"], args = baseGhcArgs}
  writeProjectFile root "unit1/U1M0.hs" $ unlines
    [ "module U1M0 where"
    , ""
    , "u1m0 :: String"
    , "u1m0 = \"u1m0\""
    ]
  writeProjectFile root "unit1/U1M1.hs" $ unlines
    [ "module U1M1 where"
    , ""
    , "import U1M0 (u1m0)"
    , "import U0M0 (u0m0)"
    , ""
    , "u1m1 :: String"
    , "u1m1 = u1m0 ++ u0m0"
    ]

-- ---------------------------------------------------------------------------
-- UI-driven repeated-rebuild project: unit1 (standalone M3), unit2 (M2 standalone, M1 -> M2).
-- ---------------------------------------------------------------------------

createUiReproProject :: FilePath -> IO ()
createUiReproProject root = do
  createDirectoryIfMissing True (root ++ "/unit1")
  writeUnitConfig root "unit1" UnitConfig {deps = [], args = baseGhcArgs}
  writeProjectFile root "unit1/M3.hs" $ unlines
    [ "module M3 where"
    , ""
    , "payload :: String"
    , "payload = \"m3\""
    ]

  createDirectoryIfMissing True (root ++ "/unit2")
  writeUnitConfig root "unit2" UnitConfig {deps = [], args = baseGhcArgs}
  writeProjectFile root "unit2/M2.hs" $ unlines
    [ "module M2 where"
    , ""
    , "payload :: String"
    , "payload = \"m2\""
    ]
  writeProjectFile root "unit2/M1.hs" $ unlines
    [ "module M1 where"
    , ""
    , "import M2 (payload)"
    , ""
    , "combined :: String"
    , "combined = payload"
    ]

uiReproTest :: TestName -> (TestProject -> TestT IO ()) -> TestTree
uiReproTest =
  projectTest "ghc-server-ui-repro" createUiReproProject

-- | Number of tasks that a generation activates for 'createUiReproProject'.
--
-- These are 2 metadata tasks and 3 module compilations.
tasksPerGeneration :: Int
tasksPerGeneration = 5

decisionActivatedCount :: [SchedulerDecision TaskKey] -> Int
decisionActivatedCount = length . filter isActivated
  where
    isActivated (DecisionActivated _ _) = True
    isActivated _ = False

decisionTerminatedCount :: [SchedulerDecision TaskKey] -> Int
decisionTerminatedCount = length . filter isTerminated
  where
    isTerminated (DecisionCompleted _ _) = True
    isTerminated (DecisionUpToDate _ _ _) = True
    isTerminated (DecisionDeduped _ _) = True
    isTerminated _ = False

-- | Poll the decision log until the @n@-th generation has been recorded and all of its tasks
-- have terminated.
-- Gives up after roughly a second.
awaitGenerationSettled :: IORef [SchedulerDecision TaskKey] -> Int -> IO ()
awaitGenerationSettled ref n = go (200 :: Int)
  where
    go 0 = pure ()
    go budget = do
      decisions <- buildDecisions ref
      let batch = decisionBatch n decisions
      if length (decisionGenerations decisions) >= n
         && decisionActivatedCount batch == tasksPerGeneration
         && decisionTerminatedCount batch == tasksPerGeneration
        then pure ()
        else threadDelay 5000 *> go (budget - 1)


-- | Three consecutive requests through 'triggerTask' that are not awaited in between must succeed.
--
-- The first request is an ordinary build, the others are forced rebuilds.
-- Two modules of the same unit with a dependency between them are promoted in the same batch.
test_uiRebuildRace :: TestTree
test_uiRebuildRace =
  uiReproTest "repeated UI rebuild ('b', 'r', 'r') does not corrupt an intra-unit dependency" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    chan <- liftIO (newEventClients defaultEventQueueCapacity)
    liftIO $ triggerTask (Just chan) cb tp.project TaskTrigger {target = Api.TargetProject, task = Api.Build False}
    liftIO $ awaitGenerationSettled _decisions 1
    liftIO $ triggerTask (Just chan) cb tp.project TaskTrigger {target = Api.TargetProject, task = Api.Build True}
    liftIO $ awaitGenerationSettled _decisions 2
    liftIO $ triggerTask (Just chan) cb tp.project TaskTrigger {target = Api.TargetProject, task = Api.Build True}
    liftIO $ awaitGenerationSettled _decisions 3
    result <- liftIO (timedStop cb)
    decisions <- liftIO (buildDecisions _decisions)
    annotate (unlines (map show decisions))
    annotate (prettyBuildResult "b, r, r" result)
    events <- liftIO (readEvents evRef)
    annotate (unlines (map show events))
    assertSuccess "b, r, r" result

-- ---------------------------------------------------------------------------
-- Test group: Basic dispatch
-- ---------------------------------------------------------------------------

test_buildAll :: TestTree
test_buildAll =
  smallTest "build entire project" \ tp -> do
    (result, events) <- runFreshAll tp
    assertSuccess "build all" result
    assertHasMetadata "unit0" events
    assertHasMetadata "unit1" events
    assertHasCompiled "unit0" events
    assertHasCompiled "unit1" events

test_metadataOnly :: TestTree
test_metadataOnly =
  smallTest "metadata only" \ tp -> do
    (result, events) <- runFresh tp [(UnitName "unit0", UnitMetadata)]
    assertSuccess "metadata only" result
    assertHasMetadata "unit0" events
    assertNoCompiled "unit0" events
    assertNoMetadata "unit1" events

test_singleUnit :: TestTree
test_singleUnit =
  smallTest "build single unit" \ tp -> do
    (result, events) <- runFresh tp [(UnitName "unit0", UnitAll)]
    assertSuccess "single unit" result
    assertHasMetadata "unit0" events
    assertHasCompiled "unit0" events
    assertNoMetadata "unit1" events
    assertNoCompiled "unit1" events

test_specificModule :: TestTree
test_specificModule =
  smallTest "build specific module" \ tp -> do
    (result, _events) <- runFresh tp
      [ (UnitName "unit0", UnitAll)
      , (UnitName "unit1", UnitMetadata)
      , (UnitName "unit1", UnitModules [ClientModule "B"])
      ]
    assertSuccess "specific module" result

test_modulesOnly :: TestTree
test_modulesOnly =
  smallTest "modules only after prior build" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    (result2, _) <- runFresh tp
      [ (UnitName "unit0", UnitMetadata)
      , (UnitName "unit1", UnitModulesOnly)
      ]
    assertSuccess "modules only" result2

test_basicDispatch :: TestTree
test_basicDispatch =
  dependentTestGroup "Basic dispatch" AllFinish
    [ test_buildAll
    , test_metadataOnly
    , test_singleUnit
    , test_specificModule
    , test_modulesOnly
    ]

-- ---------------------------------------------------------------------------
-- Test group: Cache restore
-- ---------------------------------------------------------------------------

test_cacheRestoreAll :: TestTree
test_cacheRestoreAll =
  smallTest "full rebuild from cache" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "first build" result1
    assertCacheExists tp "unit0"
    assertCacheExists tp "unit1"
    (result2, events2) <- runFreshAll tp
    assertSuccess "second build" result2
    [] === eventMetadata events2
    -- Sources unchanged: nothing is stale, so no module is recompiled.
    [] === eventCompiled events2

test_cacheMetadataNoOp :: TestTree
test_cacheMetadataNoOp =
  smallTest "metadata-only for cached unit is a no-op" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    (result2, events2) <- runFresh tp [(UnitName "unit0", UnitMetadata)]
    assertSuccess "cached metadata" result2
    [] === eventMetadata events2
    [] === eventCompiled events2

test_cacheModulesOnly :: TestTree
test_cacheModulesOnly =
  smallTest "modules-only for cached unit" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    -- Unchanged sources: nothing stale, nothing compiled.
    (result2, events2) <- runFresh tp [(UnitName "unit1", UnitModulesOnly)]
    assertSuccess "cached modules-only" result2
    assertNoMetadata "unit1" events2
    assertNoCompiled "unit1" events2
    -- With --recompile, the explicitly named unit's modules are forced stale and recompiled.
    (result3, events3) <- runFreshRecompile tp [(UnitName "unit1", UnitModulesOnly)]
    assertSuccess "forced modules-only" result3
    assertNoMetadata "unit1" events3
    assertHasCompiled "unit1" events3
    assertNoMetadata "unit0" events3
    assertNoCompiled "unit0" events3

test_cacheMixedFreshAndCached :: TestTree
test_cacheMixedFreshAndCached =
  smallTest "mixed cached and fresh units" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    assertCacheExists tp "unit0"
    deleteUnitCache tp "unit1"
    (result2, events2) <- runFresh tp [(UnitName "unit1", UnitAll)]
    assertSuccess "rebuild unit1" result2
    assertNoMetadata "unit0" events2
    assertHasMetadata "unit1" events2
    assertHasCompiled "unit1" events2

test_cacheSpecificModules :: TestTree
test_cacheSpecificModules =
  smallTest "specific modules for cached unit" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    (result2, events2) <- runFreshRecompile tp [(UnitName "unit1", UnitModules [ClientModule "B"])]
    assertSuccess "cached specific module" result2
    assertNoMetadata "unit0" events2
    assertNoMetadata "unit1" events2
    assertHasCompiled "unit1" events2

-- | Requesting a specific module does not compile its unrelated sibling modules.
test_cacheSpecificModuleDoesNotCompileSiblings :: TestTree
test_cacheSpecificModuleDoesNotCompileSiblings =
  largeTest "requesting a specific module does not compile independent sibling modules" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    (result2, events2) <- runFreshRecompile tp [(UnitName "unit1", UnitModules [ClientModule "B1"])]
    assertSuccess "cached specific module" result2
    assertNoMetadata "unit1" events2
    assertEventsContain [ModuleCompiled (UnitName "unit1") (mkModuleName "B1")] events2
    assertNoEvent isUnrelatedUnit1Compile events2
  where
    isUnrelatedUnit1Compile = \case
      ModuleCompiled (UnitName "unit1") m -> m /= mkModuleName "B1"
      _ -> False

test_cacheDeleteLeafRebuildsChain :: TestTree
test_cacheDeleteLeafRebuildsChain =
  smallTest "deleting leaf cache: leaf and dependents recompiled" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    deleteUnitCache tp "unit0"
    (result2, events2) <- runFresh tp [(UnitName "unit1", UnitAll)]
    assertSuccess "chain rebuild" result2
    assertHasMetadata "unit0" events2
    -- unit0 has no previous module graph, so all of its modules are stale and recompiled,
    -- along with the downstream closure in unit1.
    assertHasCompiled "unit0" events2
    assertNoMetadata "unit1" events2
    assertHasCompiled "unit1" events2

test_cacheDeleteMiddleUnit :: TestTree
test_cacheDeleteMiddleUnit =
  largeTest "delete middle unit cache in chain" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    deleteUnitCache tp "unit1"
    (result2, events2) <- runFresh tp [(UnitName "unit1", UnitAll)]
    assertSuccess "middle unit rebuild" result2
    assertNoMetadata "unit0" events2
    assertHasMetadata "unit1" events2
    assertHasCompiled "unit1" events2

test_cacheRestore :: TestTree
test_cacheRestore =
  dependentTestGroup "Cache restore" AllFinish
    [ test_cacheRestoreAll
    , test_cacheMetadataNoOp
    , test_cacheModulesOnly
    , test_cacheMixedFreshAndCached
    , test_cacheSpecificModules
    , test_cacheSpecificModuleDoesNotCompileSiblings
    , test_cacheDeleteLeafRebuildsChain
    , test_cacheDeleteMiddleUnit
    ]

-- ---------------------------------------------------------------------------
-- Test group: Pending pool and promotion
-- ---------------------------------------------------------------------------

test_implicitDeps :: TestTree
test_implicitDeps =
  largeTest "implicit dep units are built" \ tp -> do
    (result, events) <- runFresh tp [(UnitName "unit3", UnitAll)]
    assertSuccess "implicit deps" result
    assertHasMetadata "unit0" events
    assertHasMetadata "unit1" events
    assertHasMetadata "unit2" events
    assertHasMetadata "unit3" events
    assertHasCompiled "unit0" events
    assertHasCompiled "unit1" events
    assertHasCompiled "unit2" events
    assertHasCompiled "unit3" events

test_pendingThenEnable :: TestTree
test_pendingThenEnable =
  smallTest "pending tasks enabled by later batch" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit0", UnitMetadata)],
      recompile = False, rebuild = False
    }
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit0", UnitAll)],
      recompile = False, rebuild = False
    }
    result <- liftIO (timedStop cb)
    events <- liftIO (readEvents evRef)
    assertSuccess "pending then enable" result
    assertHasMetadata "unit0" events
    assertHasCompiled "unit0" events

test_metadataOnlyLeavesTasksPending :: TestTree
test_metadataOnlyLeavesTasksPending =
  smallTest "metadata-only leaves compile tasks pending" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit0", UnitMetadata)],
      recompile = False, rebuild = False
    }
    result <- liftIO (timedStop cb)
    events <- liftIO (readEvents evRef)
    assertSuccess "metadata pending" result
    assertHasMetadata "unit0" events
    assertNoCompiled "unit0" events

test_enabledNotDowngraded :: TestTree
test_enabledNotDowngraded =
  smallTest "enabled flag not downgraded by metadata request" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit1", UnitAll)],
      recompile = False, rebuild = False
    }
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit0", UnitMetadata)],
      recompile = False, rebuild = False
    }
    result <- liftIO (timedStop cb)
    events <- liftIO (readEvents evRef)
    assertSuccess "enabled not downgraded" result
    assertHasCompiled "unit0" events
    assertHasCompiled "unit1" events

test_sameUnitMultipleRequestTypes :: TestTree
test_sameUnitMultipleRequestTypes =
  smallTest "same unit with metadata then all in one batch" \ tp -> do
    (result, events) <- runFresh tp
      [ (UnitName "unit0", UnitMetadata)
      , (UnitName "unit0", UnitAll)
      ]
    assertSuccess "same unit multi" result
    assertHasMetadata "unit0" events
    assertHasCompiled "unit0" events

test_metadataOnlyForDep :: TestTree
test_metadataOnlyForDep =
  smallTest "metadata-only dep with compiled dependent" \ tp -> do
    (result, events) <- runFresh tp
      [ (UnitName "unit0", UnitMetadata)
      , (UnitName "unit1", UnitAll)
      ]
    assertSuccess "metadata dep" result
    assertHasMetadata "unit0" events
    assertHasMetadata "unit1" events
    assertHasCompiled "unit0" events
    assertHasCompiled "unit1" events

test_pendingPool :: TestTree
test_pendingPool =
  dependentTestGroup "Pending pool and promotion" AllFinish
    [ test_implicitDeps
    , test_pendingThenEnable
    , test_metadataOnlyLeavesTasksPending
    , test_enabledNotDowngraded
    , test_sameUnitMultipleRequestTypes
    , test_metadataOnlyForDep
    ]

-- ---------------------------------------------------------------------------
-- Test group: Multi-batch scheduling
-- ---------------------------------------------------------------------------

test_multiBatch :: TestTree
test_multiBatch =
  largeTest "three batches with overlapping deps" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit0", UnitAll)],
      recompile = False, rebuild = False
    }
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit3", UnitAll)],
      recompile = False, rebuild = False
    }
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit1", UnitAll), (UnitName "unit2", UnitAll)],
      recompile = False, rebuild = False
    }
    result <- liftIO (timedStop cb)
    events <- liftIO (readEvents evRef)
    assertSuccess "multi-batch" result
    ["unit0", "unit1", "unit2", "unit3"] === eventMetadata events

test_redundantBatch :: TestTree
test_redundantBatch =
  smallTest "redundant batch for completed units" \ tp -> do
    (cb, _, _) <- newTestBuild tp
    liftIO $ scheduleBatch cb ScheduleRequest {steps = [], recompile = False, rebuild = False}
    result1 <- liftIO (awaitBuild cb)
    assertSuccess "first batch" result1
    liftIO $ scheduleBatch cb ScheduleRequest {steps = [], recompile = False, rebuild = False}
    result2 <- liftIO (awaitBuild cb)
    assertSuccess "redundant batch" result2
    liftIO (cancel cb.thread)

-- | One request per module, submitted without waiting, builds the project.
-- Repeating the same requests on an unchanged project must not recompile anything.
test_repeatedRootBuildNoRecompile :: TestTree
test_repeatedRootBuildNoRecompile =
  chainTest "repeated root-build (one request per module, fired concurrently) is a no-op" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    let
      moduleRequest unit modName = ScheduleRequest {
        steps = [(UnitName (Text.pack unit), UnitModules [ClientModule (Text.pack modName)])],
        recompile = False, rebuild = False
      }
      rootBuild :: [ScheduleRequest]
      rootBuild = [
        moduleRequest "unit0" "A0", moduleRequest "unit0" "B0",
        moduleRequest "unit1" "A1", moduleRequest "unit1" "B1",
        moduleRequest "unit2" "A2", moduleRequest "unit2" "B2"
        ]
    liftIO $ mapM_ (scheduleBatch cb) rootBuild
    result1 <- liftIO (awaitBuild cb)
    assertSuccess "first root build" result1
    events1 <- liftIO (readEvents evRef)
    sort (eventCompiled events1) ===
      ["unit0:A0", "unit0:B0", "unit1:A1", "unit1:B1", "unit2:A2", "unit2:B2"]
    liftIO $ mapM_ (scheduleBatch cb) rootBuild
    result2 <- liftIO (timedStop cb)
    assertSuccess "repeated root build" result2
    events2 <- liftIO (drop (length events1) <$> readEvents evRef)
    [] === eventCompiled events2

test_repeatedModuleRequestNoRecompile :: TestTree
test_repeatedModuleRequestNoRecompile =
  chainTest "repeated single-module request against a persistent scheduler is a no-op" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    let request = ScheduleRequest {
          steps = [(UnitName "unit0", UnitModules [ClientModule "A0"])],
          recompile = False, rebuild = False
        }
    liftIO $ scheduleBatch cb request
    result1 <- liftIO (awaitBuild cb)
    assertSuccess "first build" result1
    events1 <- liftIO (readEvents evRef)
    -- The first build compiles the whole chain, so that the second assertion is not vacuous.
    ["unit0:A0", "unit1:A1", "unit2:A2"] === eventCompiled events1
    liftIO $ scheduleBatch cb request
    result2 <- liftIO (timedStop cb)
    assertSuccess "repeated build" result2
    -- The event log is cumulative, so the second batch's events are the suffix.
    events2 <- liftIO (drop (length events1) <$> readEvents evRef)
    [] === eventCompiled events2

test_stateAccumulation :: TestTree
test_stateAccumulation =
  smallTest "state accumulates across batches" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit0", UnitAll)],
      recompile = False, rebuild = False
    }
    result1 <- liftIO (awaitBuild cb)
    assertSuccess "batch 1" result1
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit1", UnitAll)],
      recompile = False, rebuild = False
    }
    result2 <- liftIO (timedStop cb)
    assertSuccess "batch 2" result2
    -- Metadata for unit0 runs exactly once.
    events <- liftIO (readEvents evRef)
    let metaUnit0Count = length [() | MetadataRan (UnitName "unit0") <- events]
    1 === metaUnit0Count
    assertHasMetadata "unit1" events

test_multiBatchWithCache :: TestTree
test_multiBatchWithCache =
  largeTest "batches with cache in same scheduler" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "round 1" result1
    (cb, evRef, _decisions) <- newTestBuild tp
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit0", UnitAll)],
      recompile = False, rebuild = False
    }
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps = [(UnitName "unit2", UnitAll), (UnitName "unit3", UnitAll)],
      recompile = False, rebuild = False
    }
    result2 <- liftIO (timedStop cb)
    events2 <- liftIO (readEvents evRef)
    assertSuccess "round 2" result2
    [] === eventMetadata events2

test_largeFreshBuild :: TestTree
test_largeFreshBuild =
  largeTest "full fresh build of large project" \ tp -> do
    (result, events) <- runFreshAll tp
    assertSuccess "large fresh" result
    ["unit0", "unit1", "unit2", "unit3"] === eventMetadata events
    ["unit0", "unit1", "unit2", "unit3"] === eventCompiledUnits events
    16 === length (eventCompiled events)

test_multiBatchScheduling :: TestTree
test_multiBatchScheduling =
  dependentTestGroup "Multi-batch scheduling" AllFinish
    [ test_multiBatch
    , test_redundantBatch
    , test_repeatedModuleRequestNoRecompile
    , test_repeatedRootBuildNoRecompile
    , test_stateAccumulation
    , test_multiBatchWithCache
    , test_largeFreshBuild
    ]

-- ---------------------------------------------------------------------------
-- Test group: Home-unit dependencies
-- ---------------------------------------------------------------------------

-- | With @unit1@ cached for metadata only, requesting @U1M1@ compiles its dependency @U1M0@ first.
test_cachedUnitIntraDep :: TestTree
test_cachedUnitIntraDep =
  intraDepTest "cached unit: U1M1 compiles U1M0 as dep" \ tp -> do
    -- Phase 1: build unit0 fully and run metadata for unit1 only.
    (result1, events1) <- runFresh tp
      [ (UnitName "unit0", UnitAll)
      , (UnitName "unit1", UnitMetadata)
      ]
    assertSuccess "phase 1" result1
    assertHasMetadata "unit0" events1
    assertHasMetadata "unit1" events1
    assertHasCompiled "unit0" events1
    assertNoCompiled "unit1" events1

    assertCacheExists tp "unit1"

    -- Phase 2: fresh WorkerState and scheduler.
    -- No unit1 module was compiled, so metadata re-runs and all unit1 modules are stale.
    (result2, events2) <- runFresh tp
      [(UnitName "unit1", UnitModules [ClientModule "U1M1"])]
    annotate (prettyBuildResult "phase 2" result2)
    assertSuccess "phase 2" result2
    assertHasCompiled "unit1" events2
    assertHasMetadata "unit1" events2

test_homeUnitDep :: TestTree
test_homeUnitDep =
  dependentTestGroup "Home-unit dependencies" AllFinish
    [ test_cachedUnitIntraDep
    ]

-- ---------------------------------------------------------------------------
-- Test group: Build event flows
-- ---------------------------------------------------------------------------

-- | Filter events to metadata and resolution events.
metaEvents :: [BuildEvent] -> [BuildEvent]
metaEvents =
  filter isMeta
  where
    isMeta = \case
      MetadataSkipped {} -> True
      MetadataRan {} -> True
      ResolutionComputed {} -> True
      _ -> False

assertEventsContain :: HasCallStack => [BuildEvent] -> [BuildEvent] -> TestT IO ()
assertEventsContain expected actual =
  withFrozenCallStack do
    annotate ("Expected events (subset):\n" ++ unlines (map show expected))
    annotate ("Actual events:\n" ++ unlines (map show actual))
    mapM_ (\e -> diff e elem actual) expected

assertNoEvent :: HasCallStack => (BuildEvent -> Bool) -> [BuildEvent] -> TestT IO ()
assertNoEvent predicate actual =
  withFrozenCallStack do
    let matches = filter predicate actual
    annotate ("Unexpected events:\n" ++ unlines (map show matches))
    assert (null matches)

test_eventsFreshBuild :: TestTree
test_eventsFreshBuild =
  smallTest "events: fresh build" \ tp -> do
    (result, events) <- runFreshWithEvents tp []
    assertSuccess "fresh build" result
    let u0 = UnitName "unit0"
        u1 = UnitName "unit1"
        modA = mkModuleName "A"
        modB = mkModuleName "B"
    -- Both units should run metadata fresh
    assertEventsContain [MetadataRan u0, MetadataRan u1] events
    -- Both resolved from cache
    assertEventsContain [ResolutionComputed u0, ResolutionComputed u1] events
    -- No metadata was skipped
    assertNoEvent (\case MetadataSkipped {} -> True; _ -> False) events
    -- Modules were compiled
    assertEventsContain [ModuleCompiled u0 modA, ModuleCompiled u1 modB] events

test_eventsFullCacheRestore :: TestTree
test_eventsFullCacheRestore =
  smallTest "events: full cache restore" \ tp -> do
    -- First build: populate cache
    (result1, _) <- runFresh tp []
    assertSuccess "initial build" result1
    -- Second build: everything from cache
    (result2, events) <- runFreshWithEvents tp []
    assertSuccess "cache restore" result2
    let u0 = UnitName "unit0"
        u1 = UnitName "unit1"
    -- Both units should skip metadata
    assertEventsContain [MetadataSkipped u0, MetadataSkipped u1] events
    -- Both resolved from cache
    assertEventsContain [ResolutionComputed u0, ResolutionComputed u1] events
    -- No fresh metadata
    assertNoEvent (\case MetadataRan {} -> True; _ -> False) events

test_eventsDeleteLeafCache :: TestTree
test_eventsDeleteLeafCache =
  smallTest "events: delete leaf cache" \ tp -> do
    -- First build: populate cache
    (result1, _) <- runFresh tp []
    assertSuccess "initial build" result1
    -- Delete unit0's cache
    deleteUnitCache tp "unit0"
    -- Rebuild: unit0 fresh, unit1 cached
    (result2, events) <- runFreshWithEvents tp []
    assertSuccess "rebuild" result2
    let u0 = UnitName "unit0"
        u1 = UnitName "unit1"
    -- unit0: fresh metadata, unit1: skipped
    assertEventsContain [MetadataRan u0, MetadataSkipped u1] events
    -- Both units resolved
    assertEventsContain [ResolutionComputed u0, ResolutionComputed u1] events

test_eventsMixedCacheFresh :: TestTree
test_eventsMixedCacheFresh =
  smallTest "events: mixed cached and fresh" \ tp -> do
    -- First build
    (result1, _) <- runFresh tp []
    assertSuccess "initial build" result1
    -- Delete unit1's cache, keep unit0
    deleteUnitCache tp "unit1"
    -- Rebuild unit1 explicitly
    (result2, events) <- runFreshWithEvents tp [(UnitName "unit1", UnitAll)]
    assertSuccess "rebuild" result2
    let u0 = UnitName "unit0"
        u1 = UnitName "unit1"
    -- unit0 is an implicit dep, still cached -> skip
    assertEventsContain [MetadataSkipped u0] events
    -- unit1 is fresh
    assertEventsContain [MetadataRan u1] events
    -- Both units resolved
    assertEventsContain [ResolutionComputed u1, ResolutionComputed u0] events

test_eventsMetadataOnly :: TestTree
test_eventsMetadataOnly =
  smallTest "events: metadata only" \ tp -> do
    (result, events) <- runFreshWithEvents tp [(UnitName "unit0", UnitMetadata)]
    assertSuccess "metadata only" result
    let u0 = UnitName "unit0"
    -- Metadata ran
    assertEventsContain [MetadataRan u0] events
    assertEventsContain [ResolutionComputed u0] events
    -- No modules compiled
    assertNoEvent (\case ModuleCompiled {} -> True; _ -> False) events
    -- No unit1 activity
    assertNoEvent (\case MetadataRan (UnitName "unit1") -> True; MetadataSkipped (UnitName "unit1") -> True; _ -> False) events

test_eventFlow :: TestTree
test_eventFlow =
  dependentTestGroup "Build event flows" AllFinish
    [ test_eventsFreshBuild
    , test_eventsFullCacheRestore
    , test_eventsDeleteLeafCache
    , test_eventsMixedCacheFresh
    , test_eventsMetadataOnly
    ]

-- ---------------------------------------------------------------------------
-- Test group: Implicit dep compile skip
-- ---------------------------------------------------------------------------

-- | Both units are cached and unchanged. Request @unit1:modules@ with @--recompile@.
-- unit0 is not stale, so it has no compile task. The modules of unit1 recompile.
test_implicitDepCachedSkip :: TestTree
test_implicitDepCachedSkip =
  smallTest "implicit dep: unchanged modules not recompiled" \ tp -> do
    -- Phase 1: full build to populate all caches
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    assertCacheExists tp "unit0"
    assertCacheExists tp "unit1"
    -- Phase 2: fresh WorkerState, request unit1:modules with force
    (result2, events2) <- runFreshWithEvents' True False tp [(UnitName "unit1", UnitModulesOnly)]
    assertSuccess "cached skip" result2
    let u0 = UnitName "unit0"
        u1 = UnitName "unit1"
    -- unit0 metadata skipped (unchanged)
    assertEventsContain [MetadataSkipped u0] events2
    -- unit1 metadata skipped (unchanged, --recompile does not force metadata)
    assertEventsContain [MetadataSkipped u1] events2
    -- unit0's modules are not stale: no compile tasks exist for them
    assertNoCompiled "unit0" events2
    -- unit1's modules recompiled because it's explicitly requested with force
    assertEventsContain [ModuleCompiled u1 (mkModuleName "B")] events2
    assertHasCompiled "unit1" events2

-- | Both units have metadata cached, but the compiled artifacts are deleted.
-- Digests cannot detect this, so recovery requires @--rebuild@.
test_implicitDepNoCacheCompiled :: TestTree
test_implicitDepNoCacheCompiled =
  smallTest "deleted artifacts recovered via rebuild" \ tp -> do
    -- Phase 1: full build to populate all caches
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    assertCacheExists tp "unit0"
    assertCacheExists tp "unit1"
    -- Delete unit0's interface files but keep metadata cache
    deleteModuleHiFiles tp "unit0"
    -- Phase 2: fresh WorkerState, full rebuild
    (result2, events2) <- runFreshWithEvents' False True tp []
    assertSuccess "rebuild" result2
    let u0 = UnitName "unit0"
        u1 = UnitName "unit1"
    -- Everything re-runs: metadata and all modules
    assertEventsContain [MetadataRan u0, MetadataRan u1] events2
    assertEventsContain [ModuleCompiled u0 (mkModuleName "A")] events2
    assertEventsContain [ModuleCompiled u1 (mkModuleName "B")] events2

test_implicitDepCompileSkip :: TestTree
test_implicitDepCompileSkip =
  dependentTestGroup "Implicit dep compile skip" AllFinish
    [ test_implicitDepCachedSkip
    , test_implicitDepNoCacheCompiled
    ]

-- ---------------------------------------------------------------------------
-- Test group: HPT assembly
-- ---------------------------------------------------------------------------

-- | Cache restore with a forced recompile of the dependent unit.
-- unit0:A is restored from cache, unit1:B is forced stale.
-- Afterwards unit0:A must be present in the HPT of unit0.
test_hptCacheRestore :: TestTree
test_hptCacheRestore =
  smallTest "HPT: cache restore populates cross-unit deps" \ tp -> do
    -- Phase 1: full build to populate cache and CachedDeps
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    -- Phase 2: fresh WorkerState, force unit1's modules stale
    (result2, events, stateVar) <- runFreshWithState' True False tp [(UnitName "unit1", UnitAll)]
    assertSuccess "cache restore" result2
    -- Both metadata skipped (unchanged)
    assertEventsContain [MetadataSkipped (UnitName "unit0"), MetadataSkipped (UnitName "unit1")] events
    -- unit1:B was compiled and unit0:A is in the HPT of unit0.
    assertHptHasModule stateVar "unit0" "A"
    assertHptHasModule stateVar "unit1" "B"

-- | After deleting the leaf unit's @.dyn_hi@ files, a @--rebuild@ restores the HPT
-- because every module is recompiled.
test_hptCacheRestoreNoCachedDeps :: TestTree
test_hptCacheRestoreNoCachedDeps =
  smallTest "HPT: cache restore without interface files" \ tp -> do
    -- Phase 1: full build
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    -- Delete unit0's interface files but keep metadata cache
    deleteModuleHiFiles tp "unit0"
    -- Phase 2: fresh WorkerState, full rebuild (digests cannot detect deleted outputs)
    (result2, _events, stateVar) <- runFreshWithState' False True tp []
    assertSuccess "cache restore" result2
    -- unit0:A should still be in the HPT (it was recompiled)
    assertHptHasModule stateVar "unit0" "A"
    assertHptHasModule stateVar "unit1" "B"

-- | Build only @unit0@ in session 1, then @unit1@ in session 2 with a fresh 'WorkerState'.
-- @unit1:B@ imports @unit0:A@, which is unchanged and therefore not compiled again.
test_hptCrossSessionCachedDeps :: TestTree
test_hptCrossSessionCachedDeps =
  smallTest "HPT: cross-session implicit dep skip" \ tp -> do
    -- Session 1: build unit0 fully
    (result1, events1) <- runFreshWithEvents tp [(UnitName "unit0", UnitAll)]
    assertSuccess "session 1" result1
    assertHasMetadata "unit0" events1
    assertHasCompiled "unit0" events1
    assertNoMetadata "unit1" events1
    assertNoCompiled "unit1" events1
    assertCacheExists tp "unit0"
    -- Session 2: fresh WorkerState, build unit1
    (result2, events2) <- runFreshWithEvents tp [(UnitName "unit1", UnitAll)]
    assertSuccess "session 2" result2
    assertHasMetadata "unit1" events2
    assertHasCompiled "unit1" events2
    let u1 = UnitName "unit1"
        modB = mkModuleName "B"
    -- unit0 is unchanged, so it is not stale and has no compile task.
    assertNoCompiled "unit0" events2
    -- B compiles against the cached interface of A.
    assertEventsContain [ModuleCompiled u1 modB] events2

test_hptAssembly :: TestTree
test_hptAssembly =
  dependentTestGroup "HPT assembly" AllFinish
    [ test_hptCacheRestore
    , test_hptCacheRestoreNoCachedDeps
    , test_hptCrossSessionCachedDeps
    ]

-- ---------------------------------------------------------------------------
-- Test group: Transitive dep cache restore
-- ---------------------------------------------------------------------------

-- | Delete the leaf unit's cache in a 3-unit chain.
-- Rebuilding unit0 restores unit1 and unit2 from cache.
test_cacheTransitiveChain :: TestTree
test_cacheTransitiveChain =
  chainTest "transitive dep cache: 3-unit chain" \ tp -> do
    -- Phase 1: full build
    (result1, events1) <- runFreshAll tp
    assertSuccess "initial build" result1
    assertCacheExists tp "unit0"
    assertCacheExists tp "unit1"
    assertCacheExists tp "unit2"
    -- Verify initial build compiled everything
    assertHasMetadata "unit0" events1
    assertHasMetadata "unit1" events1
    assertHasMetadata "unit2" events1
    assertHasCompiled "unit0" events1
    assertHasCompiled "unit1" events1
    assertHasCompiled "unit2" events1
    -- Delete unit0's cache and output
    deleteUnitCache tp "unit0"
    liftIO $ removePathForcibly (tp.root ++ "/output/unit0")
    liftIO $ createDirectoryIfMissing True (tp.root ++ "/output/unit0")
    -- Phase 2: rebuild unit0
    (result2, events2) <- runFreshWithEvents tp [(UnitName "unit0", UnitAll)]
    annotate (prettyBuildResult "rebuild unit0" result2)
    assertSuccess "rebuild unit0" result2
    assertHasMetadata "unit0" events2
    assertHasCompiled "unit0" events2
    -- unit1 and unit2 should be restored from cache
    assertNoMetadata "unit1" events2
    assertNoMetadata "unit2" events2

test_transitiveDepRestore :: TestTree
test_transitiveDepRestore =
  dependentTestGroup "Transitive dep cache restore" AllFinish
    [ test_cacheTransitiveChain
    , test_cacheTransitiveMultipleRoots
    ]

-- | Delete two root units' cache and output in the 4-unit project.
-- unit3 depends on unit1 and unit2, which depend on unit0.
-- After a full build, delete unit3's cache and output, rebuild unit3.
-- unit0, unit1, and unit2 (transitive deps) should be restored from cache.
test_cacheTransitiveMultipleRoots :: TestTree
test_cacheTransitiveMultipleRoots =
  largeTest "transitive dep cache: 4-unit project" \ tp -> do
    -- Phase 1: full build
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    assertCacheExists tp "unit0"
    assertCacheExists tp "unit1"
    assertCacheExists tp "unit2"
    assertCacheExists tp "unit3"
    -- Delete unit3's cache and output
    deleteUnitCache tp "unit3"
    liftIO $ removePathForcibly (tp.root ++ "/output/unit3")
    liftIO $ createDirectoryIfMissing True (tp.root ++ "/output/unit3")
    -- Phase 2: rebuild unit3
    (result2, events2) <- runFreshWithEvents tp [(UnitName "unit3", UnitAll)]
    annotate (prettyBuildResult "rebuild unit3" result2)
    assertSuccess "rebuild unit3" result2
    assertHasMetadata "unit3" events2
    assertHasCompiled "unit3" events2
    -- all transitive deps should be restored from cache
    assertNoMetadata "unit0" events2
    assertNoMetadata "unit1" events2
    assertNoMetadata "unit2" events2

-- ---------------------------------------------------------------------------
-- Top-level test tree
-- ---------------------------------------------------------------------------

-- ---------------------------------------------------------------------------
-- Test group: Execute module
-- ---------------------------------------------------------------------------

-- | Project with a single unit whose module exports @main@.
createExecProject :: FilePath -> IO ()
createExecProject root = do
  createDirectoryIfMissing True (root ++ "/unit0")
  writeUnitConfig root "unit0" UnitConfig {deps = [], args = baseGhcArgs}
  writeProjectFile root "unit0/Main.hs" $ unlines
    [ "module Main where"
    , ""
    , "main :: IO ()"
    , "main = putStrLn \"hello from execute test\""
    ]

execProjectTest :: TestName -> (TestProject -> TestT IO ()) -> TestTree
execProjectTest =
  projectTest "ghc-server-exec" createExecProject

-- | Resolve a unit in the build environment's project, failing the test when it is absent.
buildEnvUnit :: BuildEnv -> UnitName -> TestT IO Unit
buildEnvUnit buildEnv name =
  maybe (fail ("no such unit: " ++ show name)) pure (Map.lookup name buildEnv.project.units)

-- | Compile a module as object code, then execute it.
test_executeAfterCompile :: TestTree
test_executeAfterCompile =
  execProjectTest "execute module after plain compile succeeds" \ tp -> do
    (result, _) <- runFreshAll tp
    assertSuccess "compile" result
    stateVar <- liftIO (newBuildState defaultSettings)
    (buildEnv, _) <- liftIO (newBuildEnv tp stateVar)
    let name = UnitName "unit0"
    unit <- buildEnvUnit buildEnv name
    mresult <- liftIO (executeModuleTask buildEnv emptyBuildExt unit (mkModuleName "Main") (RequestId 0))
    annotate ("executeModuleTask result: " ++ show mresult)
    case mresult of
      Just (TaskSuccess Nothing) -> pure ()
      other -> fail ("Expected Just (TaskSuccess Nothing), got " ++ show other)

-- | Project with a single unit whose module's @main@ has type @IO String@.
createExecStringProject :: FilePath -> IO ()
createExecStringProject root = do
  createDirectoryIfMissing True (root ++ "/unit0")
  writeUnitConfig root "unit0" UnitConfig {deps = [], args = baseGhcArgs}
  writeProjectFile root "unit0/Main.hs" $ unlines
    [ "module Main where"
    , ""
    , "main :: IO String"
    , "main = pure \"hello from IO String main\""
    ]

execStringProjectTest :: TestName -> (TestProject -> TestT IO ()) -> TestTree
execStringProjectTest =
  projectTest "ghc-server-exec-string" createExecStringProject

-- | A module with @main :: IO String@ is compiled and executed.
-- The returned string is the task result.
test_executeStringMain :: TestTree
test_executeStringMain =
  execStringProjectTest "execute module with main :: IO String succeeds" \ tp -> do
    (result, _) <- runFreshAll tp
    assertSuccess "compile" result
    stateVar <- liftIO (newBuildState defaultSettings)
    (buildEnv, _) <- liftIO (newBuildEnv tp stateVar)
    let name = UnitName "unit0"
    unit <- buildEnvUnit buildEnv name
    mresult <- liftIO (executeModuleTask buildEnv emptyBuildExt unit (mkModuleName "Main") (RequestId 0))
    annotate ("executeModuleTask result: " ++ show mresult)
    case mresult of
      Just (TaskSuccess (Just "hello from IO String main")) -> pure ()
      other -> fail ("Expected Just (TaskSuccess (Just \"hello from IO String main\")), got " ++ show other)

test_executeModule :: TestTree
test_executeModule =
  dependentTestGroup "Execute module" AllFinish
    [ test_executeAfterCompile
    , test_executeStringMain
    , test_executeNonexistentModuleFails
    ]

-- | Executing a module that does not exist in the unit fails.
-- Only a module without @main@ is skipped.
test_executeNonexistentModuleFails :: TestTree
test_executeNonexistentModuleFails =
  execProjectTest "execute nonexistent module surfaces a failure, not a silent skip" \ tp -> do
    (result, _) <- runFreshAll tp
    assertSuccess "compile" result
    stateVar <- liftIO (newBuildState defaultSettings)
    (buildEnv, _) <- liftIO (newBuildEnv tp stateVar)
    let name = UnitName "unit0"
    unit <- buildEnvUnit buildEnv name
    mresult <- liftIO (executeModuleTask buildEnv emptyBuildExt unit (mkModuleName "DoesNotExist") (RequestId 0))
    annotate ("executeModuleTask result: " ++ show mresult)
    case mresult of
      Just (TaskFailed _) -> pure ()
      other -> fail ("Expected Just (TaskFailed _), got " ++ show other)

-- ---------------------------------------------------------------------------
-- Test group: Incremental recompilation
-- ---------------------------------------------------------------------------

-- | Project for partial-invalidation tests:
--
-- @
-- unit0: A, B (imports A), C (standalone)
-- unit1 (deps unit0): D (imports B), E (standalone)
-- @
createIncrementalProject :: FilePath -> IO ()
createIncrementalProject root = do
  createDirectoryIfMissing True (root ++ "/unit0")
  createDirectoryIfMissing True (root ++ "/unit1")
  writeUnitConfig root "unit0" UnitConfig {deps = [], args = baseGhcArgs}
  writeProjectFile root "unit0/A.hs" $ unlines
    [ "module A where"
    , "a :: String"
    , "a = \"a\""
    ]
  writeProjectFile root "unit0/B.hs" $ unlines
    [ "module B where"
    , "import A (a)"
    , "b :: String"
    , "b = a ++ \"_b\""
    ]
  writeProjectFile root "unit0/C.hs" $ unlines
    [ "module C where"
    , "c :: String"
    , "c = \"c\""
    ]
  writeUnitConfig root "unit1" UnitConfig {deps = ["unit0"], args = baseGhcArgs}
  writeProjectFile root "unit1/D.hs" $ unlines
    [ "module D where"
    , "import B (b)"
    , "d :: String"
    , "d = b ++ \"_d\""
    ]
  writeProjectFile root "unit1/E.hs" $ unlines
    [ "module E where"
    , "e :: String"
    , "e = \"e\""
    ]

incrementalTest :: TestName -> (TestProject -> TestT IO ()) -> TestTree
incrementalTest =
  projectTest "ghc-server-incremental" createIncrementalProject

-- | Editing one module recompiles exactly its downstream closure, across unit boundaries:
-- @B@ (edited) and @D@ (imports @B@, in a different unit), but not @A@ (dependency of @B@),
-- @C@ or @E@ (unrelated).
test_partialInvalidation :: TestTree
test_partialInvalidation =
  incrementalTest "editing a module recompiles only its downstream closure" \ tp -> do
    -- Session 1: full build, commits digest records.
    (result1, events1) <- runFreshAll tp
    assertSuccess "initial build" result1
    ["unit0:A", "unit0:B", "unit0:C", "unit1:D", "unit1:E"] === eventCompiled events1
    -- Edit B without changing its interface to the module graph.
    liftIO $ writeProjectFile tp.root "unit0/B.hs" $ unlines
      [ "module B where"
      , "import A (a)"
      , "b :: String"
      , "b = a ++ \"_b_edited\""
      ]
    -- Session 2: fresh scheduler and WorkerState over the same on-disk state.
    (result2, events2) <- runFreshAll tp
    assertSuccess "incremental build" result2
    -- unit0 has a changed source: metadata re-runs (incrementally).
    assertEventsContain [MetadataRan (UnitName "unit0")] events2
    -- unit1 is unchanged: metadata skipped.
    assertEventsContain [MetadataSkipped (UnitName "unit1")] events2
    -- Exactly the downstream closure of B is recompiled.
    ["unit0:B", "unit1:D"] === eventCompiled events2

-- | A touch without a content change invalidates nothing.
test_touchWithoutChange :: TestTree
test_touchWithoutChange =
  incrementalTest "touching a file without changing content recompiles nothing" \ tp -> do
    (result1, _) <- runFreshAll tp
    assertSuccess "initial build" result1
    content <- liftIO (readFile (tp.root ++ "/unit0/B.hs"))
    liftIO (length content `seq` writeProjectFile tp.root "unit0/B.hs" content)
    (result2, events2) <- runFreshAll tp
    assertSuccess "touch build" result2
    [] === eventMetadata events2
    [] === eventCompiled events2

test_incrementalRecompilation :: TestTree
test_incrementalRecompilation =
  dependentTestGroup "Incremental recompilation" AllFinish
    [ test_partialInvalidation
    , test_touchWithoutChange
    ]

-- ---------------------------------------------------------------------------
-- Test group: Persistent scheduler sessions
-- ---------------------------------------------------------------------------

-- | Schedule a full build of both units and wait for it, returning the events of that batch alone.
persistentBatch :: Build -> BuildEvents -> TestT IO (BuildResult, [BuildEvent])
persistentBatch cb evRef = do
  before <- liftIO (readEvents evRef)
  liftIO $ scheduleBatch cb ScheduleRequest {
    steps = [(UnitName "unit0", UnitAll), (UnitName "unit1", UnitAll)],
    recompile = False, rebuild = False
  }
  result <- liftIO (awaitBuild cb)
  after <- liftIO (readEvents evRef)
  pure (result, drop (length before) after)

-- | Repeating an identical request against a live scheduler compiles nothing.
--
-- The decision log is checked as well, so that the test fails when the second request produces
-- no resolutions at all.
test_persistentRepeatedRequest :: TestTree
test_persistentRepeatedRequest =
  incrementalTest "an identical repeated request on a live scheduler compiles nothing" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    (result1, events1) <- persistentBatch cb evRef
    assertSuccess "batch 1" result1
    allModules === eventCompiled events1
    (result2, events2) <- persistentBatch cb evRef
    assertSuccess "batch 2" result2
    [] === eventCompiled events2
    decisions <- liftIO (buildDecisions _decisions)
    let batch2 = decisionBatch 2 decisions
    allModules === decisionSkipped batch2
    [] === decisionActivated batch2
    liftIO (cancel cb.thread)
  where
    allModules = ["unit0:A", "unit0:B", "unit0:C", "unit1:D", "unit1:E"]

-- | After an edit, a live scheduler activates exactly the downstream closure of the edited module.
test_persistentEditBetweenRequests :: TestTree
test_persistentEditBetweenRequests =
  incrementalTest "an edit between requests on a live scheduler recompiles only the closure" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    (result1, _) <- persistentBatch cb evRef
    assertSuccess "batch 1" result1
    liftIO $ writeProjectFile tp.root "unit0/B.hs" $ unlines
      [ "module B where"
      , "import A (a)"
      , "b :: String"
      , "b = a ++ \"_b_edited\""
      ]
    (result2, events2) <- persistentBatch cb evRef
    assertSuccess "batch 2" result2
    decisions <- liftIO (buildDecisions _decisions)
    let batch2 = decisionBatch 2 decisions
    ["unit0:B", "unit1:D"] === decisionActivated batch2
    ["unit0:A", "unit0:C", "unit1:E"] === decisionSkipped batch2
    ["unit0:B", "unit1:D"] === eventCompiled events2
    liftIO (cancel cb.thread)

-- | Two overlapping requests submitted back-to-back compile the union of their targets exactly once.
test_concurrentOverlappingRequests :: TestTree
test_concurrentOverlappingRequests =
  incrementalTest "two overlapping in-flight requests do not drop or duplicate a rebuild" \ tp -> do
    (cb, evRef, _decisions) <- newTestBuild tp
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps =
        [ (UnitName "unit0", UnitModules [ClientModule "A", ClientModule "B"])
        , (UnitName "unit1", UnitModules [ClientModule "D"])
        ],
      recompile = False, rebuild = False
    }
    -- Submitted without awaiting the request above.
    -- Overlaps on unit0:B and adds unit0:C and unit1:E.
    liftIO $ scheduleBatch cb ScheduleRequest {
      steps =
        [ (UnitName "unit0", UnitModules [ClientModule "B", ClientModule "C"])
        , (UnitName "unit1", UnitModules [ClientModule "E"])
        ],
      recompile = False, rebuild = False
    }
    result <- liftIO (timedStop cb)
    events <- liftIO (readEvents evRef)
    assertSuccess "concurrent overlapping requests" result
    -- A dropped module would be missing and a duplicate would appear twice.
    ["unit0:A", "unit0:B", "unit0:C", "unit1:D", "unit1:E"] === eventCompiled events
    decisions <- liftIO (buildDecisions _decisions)
    -- unit0:B is requested by both batches and must be activated once.
    let activatedB =
          [() | DecisionActivated (ResolvedModule (UnitName "unit0") modName) _ <- decisions, moduleNameString modName == "B"]
    1 === length activatedB
    liftIO (cancel cb.thread)

-- | After a compile failure, the digests of all modules that compiled successfully are committed.
-- Repeating the request retries only the failed module.
test_failedTaskNotRetried :: TestTree
test_failedTaskNotRetried =
  incrementalTest "a request repeated after a compile failure only retries the failed module" \ tp -> do
    -- Break C, which has no imports and no dependents.
    liftIO $ writeProjectFile tp.root "unit0/C.hs" $ unlines
      [ "module C where"
      , "c :: String"
      , "c = (((("
      ]
    (cb, evRef, _decisions) <- newTestBuild tp
    (result1, events1) <- persistentBatch cb evRef
    assert (not result1.success)
    1 === length result1.compileErrors
    -- The compile event is logged at dispatch, so it also appears for the failing module.
    ["unit0:A", "unit0:B", "unit0:C", "unit1:D", "unit1:E"] === eventCompiled events1
    (result2, events2) <- persistentBatch cb evRef
    -- Only unit0:C is dispatched again. The others were committed and are up to date.
    -- The build reports the same failure.
    assert (not result2.success)
    result1.compileErrors === result2.compileErrors
    ["unit0:C"] === eventCompiled events2
    decisions <- liftIO (buildDecisions _decisions)
    let batch2 = decisionBatch 2 decisions
    diff "unit0:C" elem (decisionActivated batch2)
    diff "unit0:A" elem (decisionSkipped batch2)
    diff "unit0:B" elem (decisionSkipped batch2)
    diff "unit1:D" elem (decisionSkipped batch2)
    diff "unit1:E" elem (decisionSkipped batch2)
    liftIO (cancel cb.thread)

-- | Schedule a full build of the named units and wait for it, returning the events of that batch alone.
unitsBatch :: Build -> BuildEvents -> [UnitName] -> TestT IO (BuildResult, [BuildEvent])
unitsBatch cb evRef units = do
  before <- liftIO (readEvents evRef)
  liftIO $ scheduleBatch cb ScheduleRequest {
    steps = [(unit, UnitAll) | unit <- units],
    recompile = False, rebuild = False
  }
  result <- liftIO (awaitBuild cb)
  after <- liftIO (readEvents evRef)
  pure (result, drop (length before) after)

-- | A failure in one unit must neither be forgotten nor leak into requests for an unrelated unit.
--
-- The request for the other unit must not commit the fresh digests of the failed unit, or the failed module
-- would look unchanged when its unit is requested again.
-- It also must not report the failed unit's old error.
test_failureIsolatedToUnit :: TestTree
test_failureIsolatedToUnit =
  uiReproTest "a failure in one unit is retried after a request for an unrelated unit" \ tp -> do
    liftIO $ writeProjectFile tp.root "unit1/M3.hs" $ unlines
      [ "module M3 where"
      , "payload :: String"
      , "payload = (((("
      ]
    (cb, evRef, _decisions) <- newTestBuild tp
    (result1, events1) <- unitsBatch cb evRef [UnitName "unit1"]
    assert (not result1.success)
    ["unit1:M3"] === eventCompiled events1
    (result2, events2) <- unitsBatch cb evRef [UnitName "unit2"]
    assertSuccess "request for the unrelated unit" result2
    [] === result2.compileErrors
    ["unit2:M1", "unit2:M2"] === eventCompiled events2
    (result3, events3) <- unitsBatch cb evRef [UnitName "unit1"]
    assert (not result3.success)
    result1.compileErrors === result3.compileErrors
    ["unit1:M3"] === eventCompiled events3
    liftIO (cancel cb.thread)

test_persistentSessions :: TestTree
test_persistentSessions =
  dependentTestGroup "Persistent scheduler sessions" AllFinish
    [ test_persistentRepeatedRequest
    , test_persistentEditBetweenRequests
    , test_concurrentOverlappingRequests
    , test_failedTaskNotRetried
    , test_failureIsolatedToUnit
    ]

test_serverBuild :: TestTree
test_serverBuild =
  dependentTestGroup "GhcServer.Build" AllFinish
    [ test_basicDispatch
    , test_cacheRestore
    , test_pendingPool
    , test_multiBatchScheduling
    , test_homeUnitDep
    , test_eventFlow
    , test_implicitDepCompileSkip
    , test_hptAssembly
    , test_transitiveDepRestore
    , test_incrementalRecompilation
    , test_persistentSessions
    , test_executeModule
    , test_uiRebuildRace
    ]

