module Internal.Log where

import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, readMVar)
import Control.Monad (unless)
import Control.Monad.Catch (MonadCatch, onException)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Fixed (Milli, Pico)
import Data.Foldable (traverse_)
import Data.Hashable (hash)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Data.Time (diffUTCTime, getCurrentTime, nominalDiffTimeToSeconds)
import GHC (Ghc, Severity (SevIgnore), SrcSpan)
import GHC.Driver.DynFlags (getDynFlags)
import GHC.Driver.Errors.Types (GhcMessage (GhcDriverMessage))
import GHC.Driver.Monad qualified as GHC (logDiagnostics)
import GHC.Types.Error (DiagnosticReason (..), MessageClass (..), getCaretDiagnostic, mkLocMessageWarningGroups)
import GHC.Utils.Logger (LogAction, LogFlags (..))
import GHC.Utils.Outputable (
  Outputable,
  SDoc,
  blankLine,
  empty,
  getPprStyle,
  renderWithContext,
  setStyleColoured,
  showPprUnsafe,
  withPprStyle,
  ($$),
  ($+$),
  )
import Internal.Error (unknownMessages)
import Prelude hiding (log)
import System.Directory (createDirectoryIfMissing, doesPathExist)
import System.FilePath (addExtension, takeDirectory, (</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Error (tryIOError)
import Text.Printf (printf)
import Types.Log (Log (..), LogLevel (..), Logger (..), TraceId (..), renderSDoc)
import Types.Target (TargetSpec (..), renderTargetSpec)

-- | After the current request's target has been determined, the log state can be updated to generate more specific log
-- file paths.
setLogTarget :: MVar Log -> TargetSpec -> IO ()
setLogTarget logVar target =
  modifyMVar_ logVar \ log -> pure log {target = Just target}

mapLog :: MVar Log -> (Log -> Log) -> IO ()
mapLog logVar f =
  modifyMVar logVar \ l -> pure (f l, ())

withLog_ :: MVar Log -> (Log -> IO a) -> IO a
withLog_ logVar f =
  modifyMVar logVar \ l -> do
    res <- f l
    pure (l, res)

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

decorateDiagnostic ::
  LogFlags ->
  MessageClass ->
  SrcSpan ->
  SDoc ->
  IO SDoc
decorateDiagnostic flags msg_class srcSpan msg = do
  caretDiagnostic <-
    if log_show_caret flags
    then getCaretDiagnostic msg_class srcSpan
    else pure empty
  pure $ getPprStyle \ style ->
    withPprStyle (setStyleColoured True style) (message $+$ caretDiagnostic $+$ blankLine)
  where
    message = mkLocMessageWarningGroups (log_show_warn_groups flags) msg_class srcSpan msg

renderLogMessage :: LogFlags -> SDoc -> Text
renderLogMessage flags =
  Text.pack . renderWithContext (log_default_user_context flags)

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
writeLogFile traceId target logLines =
  either warn pure =<< tryIOError do
    createDirectoryIfMissing True (takeDirectory path)
    exists <- doesPathExist path
    unless exists do
      Text.writeFile path ""
    Text.appendFile path (Text.unlines (fst <$> logLines))
  where
    path = targetIdDir </> addExtension logName' "log"

    targetIdDir | Just (TraceId wtId) <- traceId = logDir </> wtId
                | otherwise = logDir

    warn err = dbg ("Failed to write log file for " ++ logName ++ ": " ++ show err)

    logName = maybe "global" renderTargetSpec target
    logName'
      | length logName > 250 = take 220 logName ++ "_" ++ printf "%.16x" (hash logName)
      | otherwise = logName

logFlushWith :: (Log -> [(Text, LogLevel)] -> IO a) -> MVar Log -> IO a
logFlushWith use logVar =
  modifyMVar logVar \ log@Log {other, diagnostics} -> do
    let logLines = reverse (other ++ [(msg, LogInfo) | msg <- diagnostics])
    result <- use log logLines
    pure (log {diagnostics = [], other = []}, result)

-- | Write the current session's log to a file, clear the fields in the 'MVar' and return the log lines.
logFlush :: MVar Log -> IO [Text]
logFlush =
  logFlushWith \ Log {traceId, target} logLines -> do
    writeLogFile traceId target logLines
    pure [msg | (msg, level) <- logLines, LogInfo == level]

-- | Return the log lines that 'logFlush' would return, leaving the log and the log file untouched.
logPeek :: MVar Log -> IO [Text]
logPeek logVar = do
  Log {other, diagnostics} <- readMVar logVar
  pure [msg | (msg, LogInfo) <- reverse (other ++ [(msg, LogInfo) | msg <- diagnostics])]

-- | Write the current session's log to stderr and clear the fields in the 'MVar'.
logFlushDebug :: MVar Log -> IO ()
logFlushDebug =
  logFlushWith (const (traverse_ (dbgT . fst)))

newLogger :: MVar Log -> Logger
newLogger state =
  logger
  where
    debug = logOther state LogDebug

    info = logOther state LogInfo

    logger =
      Logger {
        setTarget = setLogTarget state,
        debug,
        debugD = debug . renderSDoc,
        info,
        infoD = info . renderSDoc,
        fatal = info . renderSDoc,
        ghcAction = logGhcAction state,
        flush = logFlush state,
        peek = logPeek state
      }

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
