module Internal.Log.Logger where

import Control.Concurrent (MVar)
import Control.Monad (when)
import Data.Text (Text, pack)
import GHC.Utils.Outputable (SDoc, showPprUnsafe)
import Internal.Log.Handler (logHandler)
import Types.Log (Log, LogHandler (..), LogLevel (..), Logger (..), defaultLogLevel, newLog)

-- | Create a 'Logger' that ignores all messages less severe than the given level.
-- This doesn't apply to the GHC action.
loggerForHandler :: LogLevel -> LogHandler -> Logger
loggerForHandler level LogHandler {logAtLevel, setTarget, ghcMessage, flush, peek} =
  Logger {
    setTarget,
    debug,
    debugD = debug . renderSDoc,
    info,
    infoD = info . renderSDoc,
    fatal = fatal . renderSDoc,
    ghcMessage,
    flush,
    peek
  }
  where
    debug = atLevel LogDebug

    info = atLevel LogInfo

    fatal = atLevel LogFatal

    atLevel msgLevel msg =
      when (msgLevel >= level) (logAtLevel msgLevel msg)

loggerForLogAtLevel :: LogLevel -> MVar Log -> Logger
loggerForLogAtLevel level =
  loggerForHandler level . logHandler

loggerForLog :: MVar Log -> Logger
loggerForLog =
  loggerForLogAtLevel defaultLogLevel

newLogger :: IO Logger
newLogger =
  loggerForLog <$> newLog Nothing

-- | Render an 'SDoc' for the 'Logger' handlers.
renderSDoc :: SDoc -> Text
renderSDoc =
  pack . showPprUnsafe
