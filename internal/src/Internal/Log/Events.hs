module Internal.Log.Events where

import Control.Concurrent (MVar, readMVar)
import Control.Monad (when)
import qualified Data.Text as Text
import Data.Text (Text)
import Data.Time (nominalDiffTimeToSeconds)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Internal.Log.Handler (logHandler)
import Internal.Log.Logger (loggerForHandler)
import Prelude hiding (log)
import qualified Types.Api
import Types.Api (Event (LogMessage), Events (..))
import Types.Log (GhcLogMessage (..), Log (..), LogConfig (..), LogHandler (..), LogLevel (..), Logger (..))
import Types.Target (renderTargetSpec)

-- | Publish a 'LogMessage' with the current time.
publishLogMessage :: (Event -> IO ()) -> Text -> LogLevel -> Text -> IO ()
publishLogMessage publish category level message = do
  time <- nominalDiffTimeToSeconds <$> getPOSIXTime
  publish LogMessage {category, level = renderLevel level, message, time}
  where
    renderLevel = \case
      LogDebug -> "debug"
      LogInfo -> "info"
      LogFatal -> "fatal"

-- | Create a 'LogHandler' that publishes to the 'Events' stream in addition to the 'Log'.
-- The target is used for 'LogMessage.category'.
-- Messages less severe than 'levelEvents' are not published.
handlerWithEvents :: LogConfig -> Events -> MVar Log -> LogHandler
handlerWithEvents config events logVar =
  LogHandler {
    logAtLevel = \ level msg -> base.logAtLevel level msg *> publish level msg,
    setTarget = base.setTarget,
    ghcMessage = \ message -> do
      base.ghcMessage message
      publish message.level message.rendered,
    flush = base.flush,
    peek = base.peek
  }
  where
    base = logHandler logVar

    publish level message =
      when (level >= config.levelEvents) do
        name <- category
        publishLogMessage (events.publish . const) name level message

    category = maybe "worker" (Text.pack . renderTargetSpec) . (.target) <$> readMVar logVar

-- | Create a 'Logger' that publishes to the 'Events' stream in addition to the 'Log', ignoring messages less severe
-- than 'LogConfig.level'.
loggerWithEvents :: LogConfig -> Events -> MVar Log -> Logger
loggerWithEvents config events =
  loggerForHandler config.level . handlerWithEvents config events
