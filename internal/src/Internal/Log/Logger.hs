module Internal.Log.Logger where

import Control.Concurrent (MVar)
import Data.Text (Text, pack)
import GHC.Utils.Outputable (SDoc, showPprUnsafe)
import Internal.Log.Handler (logHandler)
import Types.Log (Log, LogHandler (..), LogLevel (..), Logger (..))

-- | Create a 'Logger' from a 'LogHandler'.
loggerForHandler :: LogHandler -> Logger
loggerForHandler LogHandler {logAtLevel, setTarget, ghcAction, flush, peek} =
  Logger {
    setTarget,
    debug,
    debugD = debug . renderSDoc,
    info,
    infoD = info . renderSDoc,
    fatal = info . renderSDoc,
    ghcAction,
    flush,
    peek
  }
  where
    debug = logAtLevel LogDebug

    info = logAtLevel LogInfo

loggerForLog :: MVar Log -> Logger
loggerForLog =
  loggerForHandler . logHandler

-- | Render an 'SDoc' for the 'Logger' handlers.
renderSDoc :: SDoc -> Text
renderSDoc =
  pack . showPprUnsafe
