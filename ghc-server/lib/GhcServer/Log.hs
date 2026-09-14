-- | Instrumentation helpers for the server's modules, publishing to the instrument channel.
module GhcServer.Log where

import Control.Concurrent.STM (atomically)
import GhcWorker.EventClients (EventClients, publishEvent)
import Control.Monad (when)
import Data.Foldable (traverse_)
import Data.IORef (newIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (nominalDiffTimeToSeconds)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Internal.Log.Logger (renderSDoc)
import Prelude hiding (log)
import System.IO qualified as IO (stderr)
import Test.Data.TestLog (emptyTestLog)
import Test.Log (testLogger)
import Types.Api (Event (..))
import Types.Log (GhcLogMessage (..), LogLevel (..), Logger (..))

-- | Push an event to the channel, if instrumentation is enabled.
emitEvent :: Maybe EventClients -> Event -> IO ()
emitEvent chan evt =
  traverse_ (\ c -> atomically (publishEvent c evt)) chan

-- | Push a 'LogMessage' event to the channel, if instrumentation is enabled.
emitLog :: Maybe EventClients -> Text -> Text -> Text -> IO ()
emitLog chan =
  emitLogWith (emitEvent chan)

-- | Publish a 'LogMessage' with the current time.
emitLogWith :: (Event -> IO ()) -> Text -> Text -> Text -> IO ()
emitLogWith publish category level message = do
  time <- nominalDiffTimeToSeconds <$> getPOSIXTime
  publish LogMessage {category, level, message, time}

-- | The level name used in 'LogMessage' events.
levelText :: LogLevel -> Text
levelText = \case
  LogDebug -> "debug"
  LogInfo -> "info"
  LogFatal -> "fatal"

-- | Wrap a 'Logger' so that every message it processes is also published as a 'LogMessage'.
--
-- Does nothing if instrumentation is disabled.
instrumentLogger :: Maybe EventClients -> String -> Logger -> Logger
instrumentLogger Nothing _ logger = logger
instrumentLogger chan category logger =
  logger {
    debug = \ msg -> logger.debug msg *> publish "debug" msg,
    debugD = \ doc -> logger.debugD doc *> publish "debug" (renderSDoc doc),
    info = \ msg -> logger.info msg *> publish "info" msg,
    infoD = \ doc -> logger.infoD doc *> publish "info" (renderSDoc doc),
    fatal = \ doc -> logger.fatal doc *> publish "fatal" (renderSDoc doc),
    ghcMessage = \ msg -> do
      logger.ghcMessage msg
      publish (maybe (levelText msg.level) (const "diagnostic") msg.diagnostic) msg.rendered
  }
  where
    publish = emitLog chan (Text.pack category)

-- | Create a logger.
--
-- When @verbose@ is 'True', debug and info messages are printed to stderr.
-- Diagnostics and errors are stored in 'Test.Data.TestLog.TestLog'.
newLogger :: Bool -> IO Logger
newLogger verbose = do
  logVar <- newIORef emptyTestLog
  let base = testLogger logVar
  pure base {
    debug,
    debugD = debug . renderSDoc,
    info = debug,
    infoD = debug . renderSDoc,
    fatal = \ message -> base.fatal message *> debug (renderSDoc message),
    ghcMessage = \ msg -> do
      base.ghcMessage msg
      debug msg.rendered
  }
  where
    debug message =
      when verbose do
        Text.hPutStrLn IO.stderr message

-- | Create a task logger that captures GHC messages and pass it to the given action.
--
-- The logger is not verbose.
withBuildLog :: (Logger -> IO a) -> IO a
withBuildLog action =
  action =<< newLogger False
