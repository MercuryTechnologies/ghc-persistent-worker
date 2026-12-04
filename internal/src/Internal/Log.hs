-- | Main logging interface.
module Internal.Log where

import Control.Concurrent (MVar)
import Control.Monad.Catch (MonadCatch, onException)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Fixed (Milli, Pico)
import Data.Foldable (traverse_)
import qualified Data.Text as Text
import Data.Text (Text)
import qualified Data.Text.IO as Text
import Data.Time (diffUTCTime, getCurrentTime, nominalDiffTimeToSeconds)
import GHC (Ghc)
import GHC.Driver.DynFlags (getDynFlags)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Driver.Monad qualified as GHC (logDiagnostics)
import GHC.Types.Error (DiagnosticReason (..))
import GHC.Utils.Logger (LogAction)
import GHC.Utils.Outputable (Outputable, SDoc, showPprUnsafe)
import Internal.Error (unknownMessages)
import Internal.Log.Diagnostic (renderLogMessage)
import Internal.Log.Handler (logFlushWith)
import Internal.Log.Logger (renderSDoc)
import Prelude hiding (log)
import System.IO (hPutStrLn, stderr)
import Types.Log (Log (..), Logger (..))

-- | Write the current session's log to stderr and clear the fields in the 'MVar'.
logFlushDebug :: MVar Log -> IO ()
logFlushDebug =
  logFlushWith (const (traverse_ (dbgT . fst)))

dbg :: MonadIO m => String -> m ()
dbg = liftIO . hPutStrLn stderr

dbgT :: MonadIO m => Text -> m ()
dbgT = liftIO . Text.hPutStrLn stderr

dbgs :: Show a => MonadIO m => a -> m ()
dbgs = dbg . show

dbgp :: Outputable a => MonadIO m => a -> m ()
dbgp = dbg . showPprUnsafe

logDebugD ::
  MonadIO m =>
  Logger ->
  SDoc ->
  m ()
logDebugD log =
  liftIO . log.debugD

ghcLogd :: SDoc -> Ghc ()
ghcLogd doc = do
  dflags <- getDynFlags
  GHC.logDiagnostics (GhcDriverMessage <$> unknownMessages WarningWithoutFlag Nothing dflags doc)

-- | Run the given computation and write the given description and the elapsed real time it took to the debug log.
logTimed ::
  MonadIO m =>
  MonadCatch m =>
  Logger ->
  Text ->
  m a ->
  m a
logTimed logger desc ma = do
  start <- liftIO getCurrentTime
  res <- onException ma do
    liftIO $ logger.debug ("Timed computation failed: " <> desc)
  liftIO do
    end <- getCurrentTime
    logger.debug (desc <> " | " <> elapsed start end)
    pure res
  where
    elapsed start end =
      Text.pack (show (realToFrac @Pico @Milli (nominalDiffTimeToSeconds (diffUTCTime end start))))

-- | Like 'logTimed', but takes an 'SDoc'.
logTimedD ::
  MonadIO m =>
  MonadCatch m =>
  Logger ->
  SDoc ->
  m a ->
  m a
logTimedD logger =
  logTimed logger . renderSDoc

logHook :: Logger -> LogAction
logHook logger flags msg_class srcSpan msg =
  traverse_ logger.ghcMessage =<< renderLogMessage flags msg_class srcSpan msg
