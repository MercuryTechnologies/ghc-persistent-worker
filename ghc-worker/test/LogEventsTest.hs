module LogEventsTest where

import Control.Monad.IO.Class (liftIO)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import GHC.Utils.Outputable (text)
import Hedgehog ((===))
import Internal.Log.Events (loggerWithEvents)
import Test.Run (unitTest)
import Test.Tasty (TestTree, testGroup)
import Types.Api (Event (..), Events (..))
import Types.Log (GhcLogMessage (..), LogConfig (..), LogLevel (..), Logger (..), defaultLogConfig, newConfiguredLog)

-- | The levels and messages of the log messages a logger publishes, oldest first, for each message the action logs.
published :: LogConfig -> (Logger -> IO ()) -> IO [(Text, Text)]
published config use = do
  ref <- newIORef []
  logVar <- newConfiguredLog config Nothing
  let events = Events {publish = \ event -> modifyIORef' ref (event 0 :)}
  use (loggerWithEvents config events logVar)
  logged <- reverse <$> readIORef ref
  pure [(level, message) | LogMessage {level, message} <- logged]

ghcFatal :: GhcLogMessage
ghcFatal =
  GhcLogMessage {rendered = "ghc gave up", diagnostic = Nothing, level = LogFatal}

test_fatalPublished :: TestTree
test_fatalPublished =
  unitTest "a fatal message is published as fatal" do
    logged <- liftIO $ published defaultLogConfig \ logger -> do
      logger.info "starting"
      logger.fatal (text "worker gave up")
      logger.ghcMessage ghcFatal
    logged === [("info", "starting"), ("fatal", "worker gave up"), ("fatal", "ghc gave up")]

test_fatalAboveEventsLevel :: TestTree
test_fatalAboveEventsLevel =
  unitTest "a fatal message is published when only fatal messages are" do
    logged <- liftIO $ published defaultLogConfig {levelEvents = LogFatal} \ logger -> do
      logger.debug "detail"
      logger.info "starting"
      logger.fatal (text "worker gave up")
      logger.ghcMessage ghcFatal
    logged === [("fatal", "worker gave up"), ("fatal", "ghc gave up")]

test_logEvents :: TestTree
test_logEvents =
  testGroup "log events" [
    test_fatalPublished,
    test_fatalAboveEventsLevel
  ]
