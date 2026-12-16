{-# LANGUAGE ApplicativeDo #-}

module GhcWorker.Run where

import BuckWorkerProto (Worker)
import Common.Grpc.Executor.Server (serveGrpcExecutor)
import Control.Applicative (many, optional, (<|>))
import Control.Concurrent (MVar, newMVar)
import Data.Aeson (eitherDecodeFileStrict')
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Data.Text (Text, pack, unpack)
import GhcWorker.EventClients (defaultEventQueueCapacity, newEventClients)
import GhcWorker.GhcHandler (ghcHandler)
import GhcWorker.Grpc (ghcMethods)
import GhcWorker.Instrumentation (WorkerStatus (..), toGrpcHandler)
import GhcWorker.Orchestration (runCentralGhcSpawned)
import Internal.Executor.Run (runExecutor)
import Internal.State (newState, withExecutorRegistry)
import Network.GRPC.Server.Protobuf (ProtobufMethodsOf)
import Network.GRPC.Server.StreamType (Methods)
import Options.Applicative (
  Parser,
  ParserInfo,
  command,
  eitherReader,
  execParser,
  flag,
  fullDesc,
  header,
  help,
  helper,
  info,
  long,
  metavar,
  option,
  progDesc,
  strOption,
  subparser,
  value,
  (<**>),
  )
import System.IO (BufferMode (..), hSetBuffering, stderr, stdout)
import System.OsPath.Extra (OsPath, fromOsPath, toOsPath)
import Types.Either (leftA)
import Internal.Executors.Registry (ExecutorRegistry)
import Types.FeatureFlags (Feature (..), parseFeatureFlag)
import Types.Log (LogConfig (..), LogLevel (..), TraceId (..), defaultLogLevel, parseLogLevel)
import Types.Orchestration (ServerSocketPath (..), serverSocketFromPath)
import Types.Settings (
  Settings (..),
  defaultExecutorRts,
  defaultSettings,
  featureOn,
  parseByteSize,
  setFeature,
  )
import Types.State (WorkerState (..))

-- | Global options for the worker, passed when the process is started, in contrast to request options stored in
-- 'BuckArgs'.
data CliOptions =
  CliOptions {
    -- | If this is given, the app should start a GHC server synchronously, listening on the given path.
    serve :: ServerSocketPath,

    -- | Runtime feature flags.
    settings :: Settings
  }
  deriving stock (Eq, Show)

-- | Parser for runtime feature flags.
settingsParser :: Parser Settings
settingsParser =
  applyFlags <$> many (
    (option (flagOption True) (long "enable" <> metavar "FEATURE" <> help "Enable an optional feature"))
    <|>
    (option (flagOption False) (long "disable" <> metavar "FEATURE" <> help "Disable an optional feature"))
  )
  where
    applyFlags = foldl' (flip ($)) defaultSettings

    flagOption enable = do
      feature <- eitherReader (first unpack . parseFeatureFlag . pack)
      pure (setFeature feature enable)

captureStdioParser :: Parser (Settings -> Settings)
captureStdioParser =
  flag id (\ settings -> settings {executorCaptureStdio = True}) (
    long "executor-capture-stdio"
    <> help "Attribute the stdout and stderr of persistent executors to their tasks"
  )

-- | Parser for '--max-bytecode', bounding the loader state size.
maxBytecodeParser :: Parser (Maybe Int)
maxBytecodeParser =
  optional (
    option (eitherReader parseByteSize) (
      long "max-bytecode"
      <> metavar "NUM[k|M|G]"
      <> help "Maximum number of BCOs in the loader state (enables eviction)"
      )
    )

-- | Parser for the log level flags.
-- The specialized levels for the log file and the event stream default to the general level.
logConfigParser :: Parser LogConfig
logConfigParser = do
  level <- levelOption "log-level" "Ignore log messages less severe than this" (value defaultLogLevel)
  file <- optional (levelOption "log-level-file" "Level for the log file, defaults to --log-level" mempty)
  events <- optional (levelOption "log-level-events" "Level for the event stream, defaults to --log-level" mempty)
  request <- optional (levelOption "log-level-request" "Level for the messages returned to the client, defaults to info" mempty)
  pure LogConfig {level, levelFile = fromMaybe level file, levelEvents = fromMaybe level events, levelRequest = fromMaybe LogInfo request}
  where
    levelOption name desc modifiers =
      option (eitherReader parseLogLevel)
        (long name <> metavar "fatal|info|debug" <> help desc <> modifiers)

executorRtsParser :: Parser [String]
executorRtsParser =
  words <$> strOption (
    long "executor-rts"
    <> metavar "OPTS"
    <> help "RTS options for executor processes, separated by spaces"
    <> value (unwords defaultExecutorRts)
  )

cliOptionsParser :: Parser CliOptions
cliOptionsParser = do
  serve <- serverSocketFromPath . toOsPath <$> strOption (long "serve" <> metavar "SOCKET" <> help "Socket path for the GHC server")
  settings <- settingsParser
  captureStdio <- captureStdioParser
  maxBytecode <- maxBytecodeParser
  logConfig <- logConfigParser
  executorRts <- executorRtsParser
  pure CliOptions {
    serve,
    settings = (captureStdio settings) {lazyByteCodeCacheLimit = maxBytecode, logConfig, executorRts}
  }

-- | Options of the @executor@ command.
data ExecutorOptions =
  ExecutorOptions {
    -- | The socket path on which the executor should listen.
    socket :: OsPath,
    -- | The prefix for the executor's log files.
    name :: Text,
    -- | The build whose log directory the executor writes to.
    traceId :: Maybe TraceId,
    -- | The JSON file with the 'Settings' of the worker that spawned the executor.
    settings :: OsPath
  }
  deriving stock (Eq, Show)

executorParser :: Parser ExecutorOptions
executorParser = do
  socket <- toOsPath <$> strOption (long "socket" <> metavar "PATH" <> help "Socket path")
  name <- strOption (long "name" <> metavar "NAME" <> help "Prefix for log files")
  traceId <- optional (TraceId <$> strOption (long "trace-id" <> metavar "ID" <> help "Build ID for the log directory"))
  settings <- toOsPath <$> strOption (long "settings" <> metavar "FILE" <> help "JSON file with the worker's settings")
  pure ExecutorOptions {socket, name, traceId, settings}

executorInfo :: ParserInfo ExecutorOptions
executorInfo =
  info (executorParser <**> helper) (progDesc "GHC bytecode executor")

-- | The worker's CLI commands.
data CliCommand =
  -- | Run the worker.
  RunWorker CliOptions
  |
  -- | Run an executor for bytecode evaluation.
  RunExecutor ExecutorOptions
  deriving stock (Eq, Show)

execModeParser :: Parser CliCommand
execModeParser =
  subparser (command "executor" (RunExecutor <$> executorInfo))
  <|>
  (RunWorker <$> cliOptionsParser)

execModeParserInfo :: ParserInfo CliCommand
execModeParserInfo =
  info (execModeParser <**> helper)
    (fullDesc <> progDesc "GHC persistent worker" <> header "ghc-worker")

-- | Construct the @worker@ service for the persistent worker.
-- Instrumentation is only active if the feature flag is enabled.
--
-- TODO pull Settings from WorkerState
createMethods ::
  Settings ->
  MVar WorkerState ->
  MVar ExecutorRegistry ->
  MVar WorkerStatus ->
  Maybe TraceId ->
  IO (Methods IO (ProtobufMethodsOf Worker))
createMethods settings state executors status traceId = do
  instrChan <-
    if featureOn FeatureInstrument settings
    then Just <$> newEventClients defaultEventQueueCapacity
    else pure Nothing
  pure (ghcMethods state instrChan (toGrpcHandler (ghcHandler state executors traceId) status state instrChan))

-- | Main function for running the default persistent worker using the provided server socket path and CLI options.
runCommandWorker :: CliOptions -> IO ()
runCommandWorker CliOptions {serve, settings} = do
  withExecutorRegistry traceId \ executors -> do
    state <- newState settings
    status <- newMVar WorkerStatus {active = 0, nextRequestId = 0}
    methods <- createMethods settings state executors status traceId
    runCentralGhcSpawned methods serve
  where
    traceId = if null serve.traceId then Nothing else Just (TraceId serve.traceId)

-- | Read the settings that a worker wrote for an executor it spawned.
readExecutorSettings :: OsPath -> IO Settings
readExecutorSettings file =
  leftA (ioError . userError) =<< eitherDecodeFileStrict' (fromOsPath file)

-- | Run an executor for bytecode evaluation.
runCommandExecutor :: ExecutorOptions -> IO ()
runCommandExecutor ExecutorOptions {socket, name, traceId, settings = settingsFile} = do
  settings <- readExecutorSettings settingsFile
  runExecutor settings name traceId (serveGrpcExecutor socket)

parseCliArgs :: IO CliCommand
parseCliArgs = execParser execModeParserInfo

runCommand :: CliCommand -> IO ()
runCommand = \case
  RunExecutor options ->
    runCommandExecutor options
  RunWorker options ->
    runCommandWorker options

workerCliMain :: IO ()
workerCliMain = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  runCommand =<< parseCliArgs
