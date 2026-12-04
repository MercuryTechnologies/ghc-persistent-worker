module Internal.Log.Handler where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, readMVar)
import Control.Monad (unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Hashable (hash)
import qualified Data.Text as Text
import Data.Text (Text)
import qualified Data.Text.IO as Text
import GHC (Severity (SevIgnore))
import GHC.Types.Error (MessageClass (..))
import GHC.Utils.Logger (LogAction)
import GHC.Utils.Outputable (blankLine, ($$))
import Internal.Log.Diagnostic (decorateDiagnostic, renderLogMessage)
import Prelude hiding (log)
import System.Directory (createDirectoryIfMissing, doesPathExist)
import System.FilePath (addExtension, takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (tryIOError)
import Text.Printf (printf)
import Types.Log (Log (..), LogConfig (..), LogHandler (..), LogLevel (..), TraceId (..))
import Types.Target (TargetSpec (..), renderTargetSpec)

-- | After the current request's target has been determined, the log state can be updated to generate more specific log
-- file paths.
setLogTarget :: MVar Log -> TargetSpec -> IO ()
setLogTarget logVar target =
  modifyMVar_ logVar \ log -> pure log {target = Just target}

mapLog :: MVar Log -> (Log -> Log) -> IO ()
mapLog logVar f =
  modifyMVar logVar \ l -> pure (f l, ())

logDiagnostics ::
  MonadIO m =>
  MVar Log ->
  Text ->
  m ()
logDiagnostics logVar msg =
  liftIO $ mapLog logVar \ Log {diagnostics, ..} ->
    Log {diagnostics = msg : diagnostics, ..}

logOther ::
  MonadIO m =>
  MVar Log ->
  LogLevel ->
  Text ->
  m ()
logOther logVar level msg =
  liftIO $ mapLog logVar \ Log {other, ..} ->
    Log {other = (msg, level) : other, ..}

-- | This mostly resembles the native GHC action, but we write everything to the 'Log' state.
logGhcAction :: MVar Log -> LogAction
logGhcAction logVar flags msg_class srcSpan msg = case msg_class of
  MCOutput -> other msg
  MCDump -> other (msg $$ blankLine)
  MCInteractive -> other msg
  MCInfo -> diagnostic msg
  MCFatal -> diagnostic msg
  MCDiagnostic SevIgnore _ _ -> pure ()
  MCDiagnostic _sev _rea _code -> diagnostic =<< decorateDiagnostic flags msg_class srcSpan msg
  where
    diagnostic = logDiagnostics logVar . renderLogMessage flags

    other = logOther logVar LogInfo . renderLogMessage flags

logDir :: FilePath
logDir =
  "/tmp/ghc-persistent-worker/log"

-- | Write the current session's log to a file in 'logDir', using the provided 'LogName' as relative path.
--
-- This name is usually the name of the module being compiled, or @metadata@.
--
-- If the session fails before the target could be determined, this is 'Nothing', so we choose @unknown@ for the file
-- name.
writeLogFile :: Maybe TraceId -> Maybe TargetSpec -> [(Text, LogLevel)] -> IO ()
writeLogFile traceId target logged =
  either warn pure =<< tryIOError do
    createDirectoryIfMissing True (takeDirectory path)
    exists <- doesPathExist path
    unless exists do
      Text.writeFile path ""
    Text.appendFile path (Text.unlines (fst <$> logged))
  where
    path = targetIdDir </> addExtension logName' "log"

    targetIdDir | Just (TraceId wtId) <- traceId = logDir </> wtId
                | otherwise = logDir

    warn err = hPutStrLn stderr ("Failed to write log file for " ++ logName ++ ": " ++ show err)

    logName = maybe "global" renderTargetSpec target
    logName'
      | length logName > 250 = take 220 logName ++ "_" ++ printf "%.16x" (hash logName)
      | otherwise = logName

-- | The messages of a 'Log' in chronological order.
logLines :: Log -> [(Text, LogLevel)]
logLines Log {other, diagnostics} =
  reverse (other ++ [(msg, LogInfo) | msg <- diagnostics])

logFlushWith :: (Log -> [(Text, LogLevel)] -> IO a) -> MVar Log -> IO a
logFlushWith use logVar =
  modifyMVar logVar \ log -> do
    result <- use log (logLines log)
    pure (log {diagnostics = [], other = []}, result)

-- | The messages that are returned to the client that sent a request.
-- Only messages that are at least as severe as 'levelRequest' are included.
requestLines :: LogConfig -> [(Text, LogLevel)] -> [Text]
requestLines config logged =
  [msg | (msg, level) <- logged, level >= config.levelRequest]

-- | Write the current session's log to a file, clear the fields in the 'MVar' and return the log lines.
-- Only messages that are at least as severe as 'levelFile' are written to the file.
logFlush :: MVar Log -> IO [Text]
logFlush =
  logFlushWith \ Log {traceId, target, config} logged -> do
    writeLogFile traceId target (filter ((>= config.levelFile) . snd) logged)
    pure (requestLines config logged)

-- | Return the log lines that 'logFlush' would return, leaving the log and the log file untouched.
logPeek :: MVar Log -> IO [Text]
logPeek logVar =
  (\ log -> requestLines log.config (logLines log)) <$> readMVar logVar

logHandler :: MVar Log -> LogHandler
logHandler state =
  LogHandler {
    logAtLevel = logOther state,
    setTarget = setLogTarget state,
    ghcAction = logGhcAction state,
    flush = logFlush state,
    peek = logPeek state
  }
