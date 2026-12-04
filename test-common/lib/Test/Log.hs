module Test.Log where

import Control.Monad (when)
import Data.Foldable (traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Text (Text)
import GHC (Severity (..))
import GHC.Types.Error (MessageClass (..))
import GHC.Utils.Logger (LogAction)
import Internal.Log (dbg, dbgT)
import Internal.Log.Diagnostic (decorateDiagnostic, renderLogMessage)
import Internal.Log.Logger (loggerForHandler, renderSDoc)
import Prelude hiding (log)
import Test.Data.TestLog (DiagnosticEntry (..), TestLog (..), emptyTestLog)
import qualified Types.Log as Log
import Types.Log (LogHandler (..), LogLevel (..), Logger)

modifyLog :: IORef a -> (a -> a) -> IO ()
modifyLog logVar f =
  atomicModifyIORef' logVar \ l -> (f l, ())

-- | Not removing data from the state since we will only use this for debugging and don't want it to influence any
-- assertions.
testLogFlush :: IORef TestLog -> IO [Text]
testLogFlush logVar = do
  TestLog {..} <- readIORef logVar
  pure (reverse (messages ++ [d.rendered | d <- diagnostics] ++ fatal))

-- | Only process messages we care about: diagnostics and fatal errors.
testGhcAction :: IORef TestLog -> LogAction
testGhcAction logRef flags msg_class srcSpan msg = case msg_class of
  MCOutput -> pure ()
  MCDump -> pure ()
  MCInteractive -> pure ()
  MCInfo -> pure ()
  MCFatal ->
    modifyLog logRef \ TestLog {..} ->
      TestLog {fatal = renderSDoc msg : fatal, ..}
  MCDiagnostic SevIgnore _ _ -> pure ()
  MCDiagnostic sev _rea code -> do
    rendered <- renderLogMessage flags <$> decorateDiagnostic flags msg_class srcSpan msg
    modifyLog logRef \ TestLog {..} ->
      TestLog {diagnostics = DiagnosticEntry {code, severity = sev, rendered} : diagnostics, ..}

testLogHandler :: IORef TestLog -> LogHandler
testLogHandler logVar =
  LogHandler {
    logAtLevel = \ level message -> modifyLog logVar \ log@TestLog {messages, fatal} ->
      if level == LogFatal
      then log {fatal = message : fatal}
      else log {messages = message : messages},
    setTarget = \ target -> modifyLog logVar \ log -> log {target = Just target},
    ghcAction = testGhcAction logVar,
    flush = testLogFlush logVar,
    peek = testLogFlush logVar
  }

testLogger :: IORef TestLog -> Logger
testLogger =
  loggerForHandler LogDebug . testLogHandler

newTestLog :: IO (Logger, IORef TestLog)
newTestLog = do
  logVar <- newIORef emptyTestLog
  pure (testLogger logVar, logVar)

dumpTestLog :: String -> Logger -> IO ()
dumpTestLog desc logger = do
  dbg $ "Test log for " ++ desc ++ ":"
  dbgT ""
  traverse_ dbgT =<< logger.flush
  dbgT ""

withTestLog ::
  Bool ->
  String ->
  ((Logger, IORef TestLog) -> IO a) ->
  IO a
withTestLog dump label action = do
  result@(log, _) <- newTestLog
  a <- action result
  when dump do
    dumpTestLog label log
  pure a
