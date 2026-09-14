{-# LANGUAGE ApplicativeDo #-}

-- | Main module for the standalone GHC build server.
module GhcServer.Run where

import Common.Grpc (runGrpcServer)
import Control.Applicative (many, optional, (<|>))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT)
import GhcServer.Cabal.Setup (cabalSetup)
import GhcServer.Data.Config (ServerConfig (..))
import GhcServer.Grpc (serverMethods)
import GhcServer.Handler (serverContext)
import GhcServer.Path (socketDirName, socketPath)
import GhcWorker.Run (featureFlagsParser, logConfigParser, maxBytecodeParser)
import Options.Applicative (
  Parser,
  ParserInfo,
  argument,
  auto,
  command,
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
  short,
  str,
  strArgument,
  subparser,
  switch,
  value,
  (<**>),
  )
import Options.Applicative.Builder (allPositional)
import System.Directory.OsPath (canonicalizePath, createDirectoryIfMissing, getCurrentDirectory)
import System.Exit (die)
import System.IO (BufferMode (..), hPutStrLn, hSetBuffering, stderr, stdout)
import System.OsPath (OsPath, (</>))
import System.OsPath.Extra (fromOsPath, toOsPath)
import Types.Settings (Settings (..))

-- | Parser for the runtime settings, using the same options as the worker.
settingsConfigParser :: Parser Settings
settingsConfigParser = do
  settings <- featureFlagsParser
  maxBytecode <- maxBytecodeParser
  logConfig <- logConfigParser
  pure settings {lazyByteCodeCacheLimit = maxBytecode, logConfig}

data ExecMode =
  ExecServer RawServerConfig
  |
  ExecCabalSetup [String]
  deriving stock (Show)

-- | Server CLI config prior to resolving the project root, which defaults to the current directory when not given
-- explicitly (see 'resolveServerConfig').
data RawServerConfig =
  RawServerConfig {
    projectRootArg :: Maybe OsPath,
    maxJobs :: Int,
    verbose :: Bool,
    jsonConfig :: Bool,
    settings :: Settings
  }
  deriving stock (Show)

-- | CLI argument parser for the server.
serverConfigParser :: Parser RawServerConfig
serverConfigParser = do
  projectRootArg <- optional (argument (toOsPath <$> str) (metavar "PROJECT_ROOT" <> help "Path to the project root directory (defaults to the current directory)"))
  maxJobs <- option auto (long "jobs" <> short 'j' <> metavar "N" <> help "Maximum concurrent jobs" <> value 4)
  verbose <- switch (long "verbose" <> short 'v' <> help "Print the build log on success")
  jsonConfig <- switch (long "json-config" <> help "Force unit.json-based project discovery even if a .cabal file is present")
  settings <- settingsConfigParser
  pure RawServerConfig {..}

-- | Resolve a 'RawServerConfig' into a 'ServerConfig', defaulting the project root to the current directory when
-- not given explicitly.
resolveServerConfig :: RawServerConfig -> IO ServerConfig
resolveServerConfig raw = do
  -- Canonicalize unconditionally: the project root is used verbatim to compute source paths recorded in
  -- on-disk caches ('cached_unit.json', 'dep_units.json') and to key in-memory scheduler task IDs
  -- ('GhcServer.Build.Schedule.PendingSource'). Two server invocations pointed at the same physical directory
  -- via different (both valid) path spellings would otherwise produce syntactically different 'OsPath' values
  -- for the same file, causing cache entries written by one invocation to silently fail to resolve pending
  -- compile tasks submitted to another -- such an unresolved pending task is never promoted, dispatched, or
  -- reported as a failure, so the request completes as a silent, incorrect "success".
  projectRoot <- maybe getCurrentDirectory pure raw.projectRootArg >>= canonicalizePath
  pure ServerConfig {
    projectRoot,
    maxJobs = raw.maxJobs,
    verbose = raw.verbose,
    jsonConfig = raw.jsonConfig,
    settings = raw.settings
  }

cabalSetupInfo :: ParserInfo ExecMode
cabalSetupInfo =
  ExecCabalSetup <$> info (many (strArgument mempty)) (allPositional <> progDesc "cabal act-as-setup proxy")

execModeParser :: Parser ExecMode
execModeParser =
  subparser (command "act-as-setup" cabalSetupInfo)
  <|>
  (ExecServer <$> serverConfigParser)

serverParserInfo :: ParserInfo ExecMode
serverParserInfo =
  info (execModeParser <**> helper)
    (fullDesc <> progDesc "Standalone GHC build server" <> header "ghc-server")

-- | Run the server: parse CLI args, start the single gRPC service ('GhcServer.Grpc.serverMethods') on a Unix
-- socket.
runServer :: IO ()
runServer = do
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering
  execParser serverParserInfo >>= \case
    ExecServer raw -> either die pure =<< runExceptT (server =<< lift (resolveServerConfig raw))
    ExecCabalSetup cabalArgs -> cabalSetup cabalArgs
  where
    server :: ServerConfig -> ExceptT String IO ()
    server config =
      lift do
        let socket = socketPath config.projectRoot
        createDirectoryIfMissing True (config.projectRoot </> socketDirName)
        ctx <- serverContext config
        hPutStrLn stderr ("Starting ghc-server on " ++ fromOsPath socket)
        runGrpcServer socket (serverMethods ctx)
