module ErrorSpansTest (test_errorSpans) where

import Control.Concurrent.MVar (readMVar)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as Aeson
import Data.IORef (readIORef)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing, mapMaybe)
import GHC.Driver.Session (DynFlags (..), GhcMode (..))
import GHC.Types.Error (diagnosticCodeNumber)
import Internal.Compile.Make (compileModuleWithDepsInHpt)
import Internal.DynFlags (modifyGlobalFlags)
import Internal.Metadata (computeMetadata)
import Internal.Session (withGhcMakeModule)
import Prelude hiding (log)
import System.Directory.OsPath (createDirectoryIfMissing)
import System.OsPath.Extra (fromOsPath, (</>))
import Test.Build (compileTarget, metadataArgs)
import Test.Cache (buildPlanEntry, cachedUnit, writeBuildPlans, writeUnitArgs)
import Test.Data.Env (SessionEnv (..), TestEnv (..))
import Test.Data.Project (BuildModule (..), GenUnit (..), ModuleKey (..))
import Test.Data.TestLog (DiagnosticEntry (..), TestLog (..))
import Test.Env (newResumeSessionEnv, newSessionEnv, withTestEnv)
import Test.Log (withTestLog)
import Test.Path (
  cachedUnitPath,
  compileTmpDir,
  moduleName,
  moduleSourcePath,
  unitDir,
  unitTmpDir,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import qualified Types.Args as Args
import Types.Args (Args (..))
import Types.BuckArgs (IsInterpreted (Compiled))
import Types.CachedDeps (CachedDeps (..))
import Types.Env (Env (..))
import Types.State (WorkerState (..))
import Types.State.Make (MakeState (..))
import Types.Target (TargetSpec (..))

unusedImportFlags :: [String]
unusedImportFlags = ["-Wunused-imports", "-Werror=unused-imports"]

errorSpansFlags :: [String]
errorSpansFlags = "-ferror-spans" : unusedImportFlags

mkModule :: Int -> BuildModule
mkModule unit =
  BuildModule {
    key = ModuleKey {unit = fromIntegral unit, number = 1, errorVariant = Nothing},
    deps = mempty,
    th = False,
    bindings = 1,
    extDeps = mempty
  }

mkUnit :: Int -> BuildModule -> GenUnit BuildModule
mkUnit unit mod_ =
  GenUnit {key = fromIntegral unit, depUnits = mempty, modules = [mod_]}

unusedImportSource :: ModuleKey -> String
unusedImportSource key =
  unlines [
    "module " ++ moduleName key ++ " where",
    "",
    "import Data.Char (isAlpha, isSpace)",
    "",
    "useAlpha :: Char -> Bool",
    "useAlpha = isAlpha"
  ]

writeModuleSource :: SessionEnv -> ModuleKey -> IO ()
writeModuleSource env key = do
  createDirectoryIfMissing True (env.sourceDir </> unitDir key.unit)
  let path = fromOsPath (env.sourceDir </> moduleSourcePath key)
  writeFile path (unusedImportSource key)

runMetadataWithFlags :: SessionEnv -> [String] -> GenUnit BuildModule -> IO ()
runMetadataWithFlags env extraFlags unit =
  withTestLog False "metadata" \ (log, logVar) -> do
    let tmpDir = env.tempDir </> unitTmpDir unit.key
        base = metadataArgs env unit
        args = base {
          Args.tempDir = Just tmpDir,
          ghcOptions = base.ghcOptions ++ extraFlags
        }
    createDirectoryIfMissing True tmpDir
    (ok, _) <- computeMetadata env.env {log, args}
    testLog <- readIORef logVar
    assertBool ("metadata failed: " ++ show testLog.fatal) ok

compileWithLog :: SessionEnv -> Args -> ModuleKey -> IO (Bool, TestLog)
compileWithLog env baseArgs key =
  withTestLog False "compile" \ (log, logVar) -> do
    let tmpDir = env.tempDir </> compileTmpDir key
        args = baseArgs {Args.tempDir = Just tmpDir}
        compileEnv = env.env {log, args}
        target = compileTarget key
    createDirectoryIfMissing True tmpDir
    res <- withGhcMakeModule Compiled target compileEnv \ _targetSpec -> do
      modifyGlobalFlags \ d -> d {ghcMode = CompManager}
      fixedNodeFlags <- liftIO ((.make.fixedNodeFlags) <$> readMVar compileEnv.state)
      compileModuleWithDepsInHpt
        compileEnv.log compileEnv.state fixedNodeFlags (TargetModule target)
    testLog <- readIORef logVar
    pure (isNothing res, testLog)

writeUnitCacheWithFlags :: SessionEnv -> [String] -> GenUnit BuildModule -> IO ()
writeUnitCacheWithFlags env extraFlags unit = do
  let opts = (metadataArgs env unit).ghcOptions ++ extraFlags
      buildPlan = Map.fromList (buildPlanEntry env <$> unit.modules)
      outFile = fromOsPath (env.tempDir </> cachedUnitPath unit.key)
  argsFile <- writeUnitArgs env.tempDir opts unit.key
  (depUnitsFile, _) <- writeBuildPlans env.tempDir unit.key []
  Aeson.encodeFile outFile (cachedUnit buildPlan argsFile depUnitsFile)

assertUnusedImportSpan :: Bool -> String -> (Bool, TestLog) -> IO ()
assertUnusedImportSpan expectEndSpan fileName (failed, testLog) = do
  assertBool "expected compile to fail under -Werror=unused-imports" failed
  let codes = mapMaybe (fmap diagnosticCodeNumber . (.code)) testLog.diagnostics
      rendered = unlines (map (.rendered) testLog.diagnostics)
      fullSpan = fileName ++ ":3:28-34:"
      startSpan = fileName ++ ":3:28:"
  codes @?= [38856]
  if expectEndSpan
    then
      assertBool
        ("expected -ferror-spans span " ++ fullSpan ++ " in:\n" ++ rendered)
        (fullSpan `isInfixOf` rendered)
    else do
      assertBool
        ("expected start-only span " ++ startSpan ++ " in:\n" ++ rendered)
        (startSpan `isInfixOf` rendered)
      assertBool
        ("unexpected end column span " ++ fullSpan ++ " in:\n" ++ rendered)
        (not (fullSpan `isInfixOf` rendered))

testFreshCompileErrorSpans :: TestEnv -> IO ()
testFreshCompileErrorSpans testEnv = do
  env <- newSessionEnv testEnv
  let mod1 = mkModule 1
      unit1 = mkUnit 1 mod1
  writeModuleSource env mod1.key
  runMetadataWithFlags env errorSpansFlags unit1
  result <- compileWithLog env env.shared.baseArgs mod1.key
  assertUnusedImportSpan True "Unit1Module1.hs" result

testUnitSwitchWithoutErrorSpans :: TestEnv -> IO ()
testUnitSwitchWithoutErrorSpans testEnv = do
  env <- newSessionEnv testEnv
  let mod1 = mkModule 1
      mod2 = mkModule 2
      unit1 = mkUnit 1 mod1
      unit2 = mkUnit 2 mod2
  writeModuleSource env mod1.key
  writeModuleSource env mod2.key
  runMetadataWithFlags env errorSpansFlags unit1
  _ <- compileWithLog env env.shared.baseArgs mod1.key
  runMetadataWithFlags env unusedImportFlags unit2
  result <- compileWithLog env env.shared.baseArgs mod2.key
  assertUnusedImportSpan False "Unit2Module1.hs" result

testResumeCompileErrorSpans :: TestEnv -> IO ()
testResumeCompileErrorSpans testEnv = do
  env <- newSessionEnv testEnv
  let mod1 = mkModule 1
      unit1 = mkUnit 1 mod1
  writeModuleSource env mod1.key
  writeUnitCacheWithFlags env errorSpansFlags unit1
  resumeEnv <- newResumeSessionEnv env
  let resumeArgs = resumeEnv.shared.baseArgs {
        homeUnit = Just (env.tempDir </> cachedUnitPath unit1.key),
        Args.cachedDeps = Just (CachedDeps [])
      }
  result <- compileWithLog resumeEnv resumeArgs mod1.key
  assertUnusedImportSpan True "Unit1Module1.hs" result

test_errorSpans :: TestTree
test_errorSpans =
  withTestEnv \ getTestEnv ->
    testGroup "error spans" [
      testCase "fresh compile preserves -ferror-spans on SourceError" do
        testFreshCompileErrorSpans =<< getTestEnv,
      testCase "unit switch without -ferror-spans omits end column" do
        testUnitSwitchWithoutErrorSpans =<< getTestEnv,
      testCase "resume compile preserves -ferror-spans via --home-unit cache" do
        testResumeCompileErrorSpans =<< getTestEnv
    ]
