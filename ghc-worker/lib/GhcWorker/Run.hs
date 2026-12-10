{-# LANGUAGE ApplicativeDo #-}

module GhcWorker.Run where

import BuckWorkerProto (Worker)
import Control.Applicative (many, optional, (<|>))
import Control.Concurrent (MVar, newMVar)
import Control.Exception (SomeException, displayException, try)
import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Data.Text (pack, unpack)
import GhcWorker.EventClients (defaultEventQueueCapacity, newEventClients)
import GhcWorker.GhcHandler (ghcHandler)
import GhcWorker.Grpc (ghcMethods)
import GhcWorker.Instrumentation (WorkerStatus (..), toGrpcHandler)
import GhcWorker.Orchestration (runCentralGhcSpawned)
import GhcWorker.Recording (Recorder, traceRequests, withRecorder)
import GhcWorker.ThreadDump (installThreadDumpHandler)
import Internal.Diagnostics (workerUptime)
import Internal.State (newState)
import Network.GRPC.Server.Protobuf (ProtobufMethodsOf)
import Network.GRPC.Server.StreamType (Methods)
import Options.Applicative (
  Parser,
  ParserInfo,
  eitherReader,
  execParser,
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
  value,
  (<**>),
  )
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)
import System.OsPath.Extra (toOsPath)
import Types.FeatureFlags (Feature (..), parseFeatureFlag)
import Types.Log (LogConfig (..), LogLevel (..), TraceId (..), defaultLogLevel, parseLogLevel)
import Types.Orchestration (ServerSocketPath (..), serverSocketFromPath)
import Types.Settings (Settings (..), defaultSettings, featureOn, parseByteSize, setFeature)
import Types.State (WorkerState (..))

-- | Global options for the worker, passed when the process is started, in contrast to request options stored in
-- 'BuckArgs'.
data CliOptions =
  CliOptions {
    -- | If this is given, the app should start a GHC server synchronously, listening on the given path.
    serve :: ServerSocketPath,

    -- | Runtime feature flags.
    settings :: Settings,

    -- | Append each request's receipt and end to this file, to replay them with
    -- @ghc-worker-replay@.
    recordRequests :: Maybe FilePath
  }
  deriving stock (Eq, Show)

-- | Parser for runtime feature flags.
featureFlagsParser :: Parser Settings
featureFlagsParser =
  applyFlags <$> many (
    (option (flagOption True) (long "enable" <> metavar "FEATURE" <> help "Enable an optional feature"))
    <|>
    (option (flagOption False) (long "disable" <> metavar "FEATURE" <> help "Disable an optional feature"))
  )
  where
    applyFlags = foldl' (flip ($)) defaultSettings

    flagOption value = do
      feature <- eitherReader (first unpack . parseFeatureFlag . pack)
      pure (setFeature feature value)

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

cliOptionsParser :: Parser CliOptions
cliOptionsParser = do
  serve <- serverSocketFromPath . toOsPath <$> strOption (long "serve" <> metavar "SOCKET" <> help "Socket path for the GHC server")
  features0 <- featureFlagsParser
  maxBytecode <- maxBytecodeParser
  logConfig <- logConfigParser
  recordRequests <- optional $ strOption $
    long "record-requests"
    <> metavar "FILE"
    <> help "Append a JSON line to FILE when a request is received and when it finishes"
  pure CliOptions {
    serve,
    settings = features0 {lazyByteCodeCacheLimit = maxBytecode, logConfig},
    recordRequests
  }

cliOptionsParserInfo :: ParserInfo CliOptions
cliOptionsParserInfo =
  info (cliOptionsParser <**> helper)
    (fullDesc <> progDesc "GHC persistent worker" <> header "ghc-worker")

-- | Construct the @worker@ service for the persistent worker.
-- Instrumentation is only active if the feature flag is enabled.
createMethods ::
  Settings ->
  MVar WorkerState ->
  MVar WorkerStatus ->
  Maybe TraceId ->
  Maybe Recorder ->
  IO (Methods IO (ProtobufMethodsOf Worker))
createMethods settings state status traceId recorder = do
  instrChan <-
    if featureOn FeatureInstrument settings
    then Just <$> newEventClients defaultEventQueueCapacity
    else pure Nothing
  let handler = toGrpcHandler (ghcHandler state traceId) status state instrChan
  pure (ghcMethods state instrChan (traceRequests recorder handler))

-- | Main function for running the default persistent worker using the provided server socket path and CLI options.
runWorker :: CliOptions -> IO ()
runWorker CliOptions {serve, settings, recordRequests} = do
  _ <- workerUptime
  installThreadDumpHandler traceId
  state <- newState settings
  status <- newMVar WorkerStatus {active = 0, nextRequestId = 0}
  withRecorder recordRequests \ recorder -> do
    methods <- createMethods settings state status traceId recorder
    runCentralGhcSpawned methods serve
  where
    traceId = if null serve.traceId then Nothing else Just (TraceId serve.traceId)

parseCliArgs :: IO CliOptions
parseCliArgs = execParser cliOptionsParserInfo

-- | The worker executable's main function.
workerMain :: IO ()
workerMain = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  try (runWorker =<< parseCliArgs) >>= \case
    Right () ->
      hPutStrLn stderr "Worker terminated without cancellation."
    Left (err :: SomeException) ->
      hPutStrLn stderr ("Worker terminated with exception: " ++ displayException err)
