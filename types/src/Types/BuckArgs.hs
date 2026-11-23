module Types.BuckArgs where

import Control.Applicative ((<|>))
import Control.Exception (throwIO)
import Control.Monad (join)
import Data.Aeson (FromJSON, eitherDecodeFileStrict')
import Data.Coerce (coerce)
import Data.Foldable (toList)
import Data.List (dropWhileEnd, intercalate)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.List.Split (splitOn)
import Data.Map (Map)
import qualified Data.Map.Strict as Map
import Data.Map.Strict ((!?))
import Data.Maybe (fromMaybe, isJust)
import GHC (mkModule, mkModuleName)
import GHC.Paths (libdir)
import GHC.Unit (Definite (..), GenUnit (RealUnit), stringToUnitId)
import System.OsPath.Extra (OsPath, encodeUtf, fromOsPath, takeDirectory, toOsPath)
import qualified Types.Args
import Types.Args (
  Args (Args),
  BuildPlanField (..),
  TargetId (..),
  UnitName (..),
  buildPlanAll,
  buildPlanKey,
  parseBuildPlanKey,
  )
import Types.Compat.GHC914 (sanitizeGhcArgs)
import Types.Grpc (CommandEnv (..), RequestArgs (..))
import Types.Settings (Settings, defaultSettings)
import Types.Target (ModuleTarget (..))

data Mode =
  ModeCompile
  |
  ModeLink
  |
  ModeMetadata
  |
  -- | Evaluate an expression in the context of a module as bytecode.
  ModeEvaluate
  |
  ModeUnknown String
  deriving stock (Eq, Show)

parseMode :: String -> Mode
parseMode = \case
  "compile" -> ModeCompile
  "link" -> ModeLink
  "metadata" -> ModeMetadata
  "evaluate" -> ModeEvaluate
  mode -> ModeUnknown mode

data IsInterpreted =
  Compiled
  |
  Interpreted
  deriving stock (Eq, Show)

data BuckArgs =
  BuckArgs {
    topdir :: Maybe String,
    abiOut :: Maybe String,
    buck2Dep :: Maybe String,
    buck2PackageDb :: [String],
    buck2PackageDbDep :: Maybe String,
    unit :: Maybe String,
    buildPlan :: Maybe String,
    -- | The build plan fields included in the JSON.
    fields :: Maybe (NonEmpty String),
    moduleName :: Maybe String,
    depModules :: Maybe String,
    depUnits :: Maybe String,
    depUnitsStatic :: Maybe String,
    homeUnit :: Maybe OsPath,
    workerTargetId :: Maybe TargetId,
    pluginDb :: Maybe String,
    env :: Map String String,
    binPath :: [OsPath],
    tempDir :: Maybe OsPath,
    ghcDirFile :: Maybe String,
    ghcDbFile :: Maybe String,
    ghcArgsFile :: Maybe String,
    perModuleFlagsJsonFile :: Maybe OsPath,
    ghcOptions :: [String],
    multiplexerCustom :: Bool,
    mode :: Maybe Mode,
    envKey :: Maybe String,
    closeInput :: Maybe String,
    closeOutput :: Maybe String,
    isBinary :: Bool,
    interp :: IsInterpreted,
    unitBuckArgsPath :: Maybe String,
    depUnitsPath :: Maybe String,
    -- | The expression to evaluate, in evaluation mode.
    expression :: Maybe String,
    -- | Name used to tag log output for evaluation mode.
    evalTargetName :: Maybe String,
    -- | Interpret an @IO (Int, Int)@ result of 'expression' as @(total, failed)@, failing the evaluation if @failed /= 0@.
    evalCountFailures :: Bool,
    -- | Id of the executor process for evaluation mode.
    executor :: Maybe String,
    -- | Environment variables to set in the executor process while running the expression (@--eval-env KEY=VALUE@).
    evalEnv :: [(String, String)]
  }
  deriving stock (Eq, Show)

emptyBuckArgs :: Map String String -> BuckArgs
emptyBuckArgs env =
  BuckArgs {
    topdir = Nothing,
    abiOut = Nothing,
    buck2Dep = Nothing,
    buck2PackageDb = [],
    buck2PackageDbDep = Nothing,
    unit = Nothing,
    buildPlan = Nothing,
    fields = Nothing,
    moduleName = Nothing,
    depModules = Nothing,
    depUnits = Nothing,
    depUnitsStatic = Nothing,
    homeUnit = Nothing,
    workerTargetId = Nothing,
    pluginDb = Nothing,
    env,
    binPath = [],
    tempDir = toOsPath <$> env !? "TMPDIR",
    ghcDirFile = Nothing,
    ghcDbFile = Nothing,
    ghcArgsFile = Nothing,
    perModuleFlagsJsonFile = Nothing,
    ghcOptions = [],
    multiplexerCustom = False,
    mode = Nothing,
    envKey = Nothing,
    closeInput = Nothing,
    closeOutput = Nothing,
    isBinary = False,
    interp = Compiled,
    unitBuckArgsPath = Nothing,
    depUnitsPath = Nothing,
    expression = Nothing,
    evalTargetName = Nothing,
    evalCountFailures = False,
    executor = Nothing,
    evalEnv = []
  }

options :: Map String ([String] -> BuckArgs -> Either String ([String], BuckArgs))
options =
  [
    withArg "--abi-out" \ z a -> z {abiOut = Just a},
    withArg "--buck2-dep" \ z a -> z {buck2Dep = Just a},
    withArg "--buck2-package-db" \ z a -> z {buck2PackageDb = a : z.buck2PackageDb},
    withArg "--buck2-packagedb-dep" \ z a -> z {buck2PackageDbDep = Just a},
    withArg "--dep-modules" \ z a -> z {depModules = Just a},
    withArg "--dep-units" \ z a -> z {depUnits = Just a},
    withArg "--dep-units-static" \ z a -> z {depUnitsStatic = Just a},
    withOsPathArg "--home-unit" \ z a -> z {homeUnit = Just a},
    withArg "--extra-env-key" \ z a -> z {envKey = Just a},
    withArgErr "--extra-env-value" \ z a -> addEnv z a,
    withArg "--worker-target-id" \ z a -> z {workerTargetId = Just (TargetId a)},
    withArg "--worker-socket" const,
    withArg "--plugin-db" \ z a -> z {pluginDb = Just a},
    withArg "--ghc-dir" \ z a -> z {ghcDirFile = Just a},
    withArg "--unit" \ z a -> z {unit = Just a},
    withArg "--build-plan" \ z a -> z {buildPlan = Just a},
    withArg "--fields" \ z a -> z {fields = nonEmpty (splitOn "," a)},
    withArg "--module" \ z a -> z {moduleName = Just a},
    withArg "--ghc-args" \ z a -> z {ghcArgsFile = Just a},
    withOsPathArg "--per-module-flags" \ z a -> z {perModuleFlagsJsonFile = Just a},
    withArg "--extra-pkg-db" \ z a -> z {ghcDbFile = Just a},
    withOsPathArg "--bin-path" \ z a -> z {binPath = a : z.binPath},
    withOsPathArg "--bin-exe" \ z a -> z {binPath = takeDirectory a : z.binPath},
    withArg "--worker-mode" \ z a -> z {mode = Just (parseMode a)},
    flag "--worker-multiplexer-custom" \ z -> z {multiplexerCustom = True},
    flag "--unit-is-binary" \ z -> z {isBinary = True},
    withArg "--unit-buck-args-path" \ z a -> z {unitBuckArgsPath = Just a},
    withArg "--dep-units-path" \ z a -> z {depUnitsPath = Just a},
    withArg "--close-input" \z a -> z {closeInput = Just a},
    withArg "--close-output" \z a -> z {closeOutput = Just a},
    flag "--interp" \ z -> z {interp = Interpreted},
    withArg "--expression" \ z a -> z {expression = Just a},
    withArg "--eval-target-name" \ z a -> z {evalTargetName = Just a},
    withArg "--executor" \ z a -> z {executor = Just a},
    flag "--eval-count-failures" \ z -> z {evalCountFailures = True},
    withArgErr "--eval-env" \ z a -> addEvalEnv z a,
    ("-c", \ rest z -> Right (rest, z {mode = Just ModeCompile})),
    ("-M", \ rest z -> Right (rest, z {mode = Just ModeMetadata}))
  ]
  where
    addEvalEnv z a = case break (== '=') a of
      (key, '=' : value) -> Right z {evalEnv = z.evalEnv ++ [(key, value)]}
      _ -> Left ("--eval-env needs an argument of the form KEY=VALUE (arg: " ++ a ++ ")")

    addEnv z a = case z.envKey of
      Just key -> Right z {env = Map.insert key a z.env, envKey = Nothing}
      Nothing -> Left ("--extra-env-value used without preceding --extra-env-key (arg: " ++ a ++ ")")

    flag name f = (name, \ rest z -> Right (rest, f z))

    withArg name f = (name, \ argv z -> takeArg name argv (Right . f z))

    withArgErr name f = (name, \ argv z -> takeArg name argv (f z))

    withOsPathArg name f = (name, \ argv z -> takeOsPathArg name argv (Right . f z))

    takeArg name argv store = case argv of
      [] -> Left (name ++ " needs an argument")
      arg : rest -> do
        new <- store arg
        Right (rest, new)

    takeOsPathArg name argv store = takeArg name argv $ \arg -> case encodeUtf arg of
      Left e -> Left ("could not encode " ++ name ++ "=" ++ arg ++ ": " ++ show e)
      Right p -> store p

parseBuckArgs :: CommandEnv -> RequestArgs -> Either String BuckArgs
parseBuckArgs env =
  spin (emptyBuckArgs (coerce env)) . coerce
  where
    spin z = \case
      ('-' : 'B' : path) : rest -> spin z {topdir = Just path} rest
      arg : args -> do
        (rest, new) <- fromMaybe (equalsArg arg) (options !? arg) args z
        spin new rest
      [] -> Right z {ghcOptions = reverse z.ghcOptions}

    -- For @--worker-target-id=worker1@ style args
    equalsArg arg rest z
      | (name, '=' : value) <- break ('=' ==) arg
      , Just handler <- options !? name
      = handler (value : rest) z
      | otherwise
      = ghcOption arg rest z

    -- Let GHC handle the arg
    ghcOption arg rest z = Right (rest, z {ghcOptions = arg : z.ghcOptions})

decodeJsonArg ::
  FromJSON a =>
  String ->
  OsPath ->
  IO a
decodeJsonArg desc file =
  eitherDecodeFileStrict' (fromOsPath file) >>= \case
    Right a -> pure a
    Left err -> throwIO (userError ("Invalid JSON in file for " ++ desc ++ ": " ++ err ++ " (" ++ fromOsPath file ++ ")"))

-- | @CompileHpt@ can either process a source file or pick a previously constructed @ModSummary@ from the module graph.
-- In the latter case, we need both a unit ID and a module name, which is ensured here.
checkModuleTarget ::
  BuckArgs ->
  IO (Maybe ModuleTarget)
checkModuleTarget args =
  case (args.unit, args.moduleName) of
    (Nothing, Just _) ->
      throwIO (userError "Specified --module without --unit")
    (Just unit, Just name) ->
      pure (Just (ModuleTarget (mkModule (RealUnit (Definite (stringToUnitId unit))) (mkModuleName name))))
    _ ->
      pure Nothing

parseField :: String -> IO (NonEmpty BuildPlanField)
parseField = \case
  "all" -> pure buildPlanAll
  key -> maybe (invalid key) (pure . pure) (parseBuildPlanKey key)
  where
    invalid key =
      throwIO (userError ("Invalid value for --fields: " ++ key ++ ". Possible choices: " ++ keys))

    keys = intercalate " | " ("all" : (buildPlanKey <$> toList buildPlanAll))

toGhcArgs :: BuckArgs -> Maybe Settings -> IO Args
toGhcArgs args settings = do
  cachedDeps <- traverse (decodeJsonArg "--dep-modules" . toOsPath) args.depModules
  cachedBuildPlans <- traverse (decodeJsonArg "--dep-units" . toOsPath) args.depUnits
  staticBuildPlans <- traverse (decodeJsonArg "--dep-units-static" . toOsPath) args.depUnitsStatic
  -- Buck specifies @-B@, which can be used to include more packages in the global package DB.
  -- While this is done by @ghcWithPackages@ from nixpkgs, it is likely redundant, but doesn't hurt.
  -- In any case, we default to @libdir@ from @ghc-paths@, which returns the directory in the distribution used by the
  -- GHC that compiled this binary.
  topdir <- (<|> (args.topdir <|> Just libdir)) <$> readPath args.ghcDirFile
  buildPlan <- traverse encodeUtf args.buildPlan
  fields <- fmap join <$> traverse (traverse parseField) args.fields
  packageDb <- readPath args.ghcDbFile
  -- When a module name was specified, we don't read any args because we can't use them when picking @ModSummary@ from
  -- the module graph.
  ghcArgs <-
    if isJust args.moduleName
    then pure []
    else maybe args.ghcOptions lines <$> traverse readFile args.ghcArgsFile
  perModuleFlags <-
    maybe (pure Map.empty) (decodeJsonArg "--per-module-flags") args.perModuleFlagsJsonFile
  moduleTarget <- checkModuleTarget args
  pure Args {
    topdir,
    workerTargetId = args.workerTargetId,
    binPath = args.binPath,
    tempDir = args.tempDir,
    unit = UnitName . stringToUnitId <$> args.unit,
    buildPlan,
    fields,
    moduleTarget,
    ghcOptions = sanitizeGhcArgs ghcArgs ++ foldMap packageDbArg packageDb ++ foldMap packageDbArg args.buck2PackageDb,
    perModuleFlags,
    cachedBuildPlans,
    staticBuildPlans,
    cachedDeps,
    homeUnit = args.homeUnit,
    isBinary = args.isBinary,
    settings = fromMaybe defaultSettings settings,
    unitArgsPath = args.ghcArgsFile,
    unitBuckArgsPath = args.unitBuckArgsPath,
    depUnitsPath = args.depUnitsPath,
    expression = args.expression,
    evalTargetName = args.evalTargetName,
    evalCountFailures = args.evalCountFailures,
    executor = args.executor,
    evalEnv = args.evalEnv
  }
  where
    packageDbArg path = ["-package-db", path]
    readPath = fmap (fmap (dropWhileEnd ('\n' ==))) . traverse readFile

-- | Arguments interpreted by the worker directly that need to be applied again when restoring module graphs from cache.
data CachedBuckArgs =
  CachedBuckArgs {
    cachedBinPath :: [OsPath]
  }
  deriving stock (Eq, Show)

emptyCachedBuckArgs :: CachedBuckArgs
emptyCachedBuckArgs =
  CachedBuckArgs {
    cachedBinPath = []
  }

cachedOptions :: Map String ([String] -> CachedBuckArgs -> Either String ([String], CachedBuckArgs))
cachedOptions =
  [
    withArg "--bin-path" \ z a -> z {cachedBinPath = a : z.cachedBinPath},
    withArg "--bin-exe" \ z a -> z {cachedBinPath = takeDirectory a : z.cachedBinPath}
  ]
  where
    withArg name f = (name, \ argv z -> takeOsPathArg name argv (Right . f z))

    takeArg name argv store = case argv of
      [] -> Left (name ++ " needs an argument")
      arg : rest -> do
        new <- store arg
        Right (rest, new)

    takeOsPathArg name argv store = takeArg name argv $ \arg -> case encodeUtf arg of
      Left e -> Left ("could not encode " ++ name ++ "=" ++ arg ++ ": " ++ show e)
      Right p -> store p

parseCachedBuckArgs :: [String] -> Either String CachedBuckArgs
parseCachedBuckArgs =
  spin emptyCachedBuckArgs
  where
    spin z = \case
      arg : args -> do
        (rest, new) <- fromMaybe (equalsArg arg) (cachedOptions !? arg) args z
        spin new rest
      [] -> Right z

    equalsArg arg rest z
      | (name, '=' : value) <- break ('=' ==) arg
      , Just handler <- cachedOptions !? name
      = handler (value : rest) z
      | otherwise
      = Left ("Unknown option in cached Buck args: " ++ arg)
