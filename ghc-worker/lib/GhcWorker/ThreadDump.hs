-- | A dump of every Haskell thread in the worker, written when the worker receives @SIGQUIT@, so
-- that a hung worker can say what it is blocked on.
module GhcWorker.ThreadDump (
  installThreadDumpHandler,
  threadDumpDir,
  renderThreadDump,
  writeThreadDump,
) where

import Control.Concurrent (ThreadId, myThreadId)
import Control.Exception (SomeException, displayException, try)
import Control.Monad (void)
import Data.Time (getCurrentTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import GHC.Conc.Sync (listThreads, threadLabel, threadStatus)
import GHC.Stack.CloneStack (StackEntry (..), cloneThreadStack, decode)
import Internal.Diagnostics (
  diagLine,
  inFlightRequests,
  renderInFlight,
  requestOfThread,
  workerUptime,
  )
import Internal.Log.Handler (logDir)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO (hPutStr, stderr)
import System.Posix.Process (getProcessID)
import System.Posix.Signals (Handler (Catch), installHandler, sigQUIT)
import System.Timeout (timeout)
import Types.Log (TraceId (..))

-- | The directory for the dumps: the worker's log directory, named after the trace id, or after
-- the process id when there is none.
threadDumpDir :: Maybe TraceId -> IO FilePath
threadDumpDir traceId = do
  pid <- getProcessID
  pure (logDir </> maybe (show pid) (.string) traceId)

-- | The frames of a thread's stack, decoded with the info table map, innermost first.
-- Cloning waits for the thread's capability, so give up after a while rather than hang the dump.
renderStack :: ThreadId -> IO [String]
renderStack tid =
  try (timeout 2_000_000 (decode =<< cloneThreadStack tid)) >>= \case
    Right (Just []) -> pure ["    (no frames with info table provenance)"]
    Right (Just entries) -> pure (fmap frame (reverse entries))
    Right Nothing -> pure ["    (cloning the stack timed out)"]
    Left (err :: SomeException) ->
      pure ["    (cloning the stack failed: " ++ displayException err ++ ")"]
  where
    frame StackEntry {functionName, moduleName, srcLoc} =
      "    " ++ moduleName ++ "." ++ functionName ++ " (" ++ srcLoc ++ ")"

renderThread :: ThreadId -> ThreadId -> IO [String]
renderThread self tid = do
  label <- threadLabel tid
  status <- threadStatus tid
  request <- requestOfThread tid
  stack <- if tid == self then pure ["    (the thread writing this dump)"] else renderStack tid
  let
    header =
      unwords $
        [show tid, "label:", maybe "-" show label, "status:", show status]
        ++ foldMap (\ n -> ["request:", show n]) request
  pure (header : stack)

-- | Every thread with its label, status and decoded stack, then the table of requests in flight.
renderThreadDump :: IO String
renderThreadDump = do
  self <- myThreadId
  threads <- listThreads
  now <- workerUptime
  rendered <- traverse (renderThread self) threads
  requests <- inFlightRequests
  pure $ unlines $
    ["Thread dump at worker uptime " ++ show now ++ "s, " ++ show (length threads) ++ " threads"]
    ++ concat rendered
    ++ [""]
    ++ renderInFlight now requests

-- | Write a dump to stderr and to a file in 'threadDumpDir', and return the file's path.
writeThreadDump :: Maybe TraceId -> IO FilePath
writeThreadDump traceId = do
  dump <- renderThreadDump
  hPutStr stderr dump
  dir <- threadDumpDir traceId
  pid <- getProcessID
  stamp <- formatTime defaultTimeLocale "%Y%m%dT%H%M%S%3q" <$> getCurrentTime
  let path = dir </> ("threads-" ++ show pid ++ "-" ++ stamp ++ ".txt")
  createDirectoryIfMissing True dir
  writeFile path dump
  pure path

-- | Write a dump each time the process receives @SIGQUIT@.
-- The handler runs in a thread of its own, so the worker keeps serving.
installThreadDumpHandler :: Maybe TraceId -> IO ()
installThreadDumpHandler traceId =
  void (installHandler sigQUIT (Catch dump) Nothing)
  where
    dump = do
      diagLine "SIGQUIT received, writing a thread dump"
      try (writeThreadDump traceId) >>= \case
        Right path -> diagLine ("Thread dump written to " ++ path)
        Left (err :: SomeException) -> diagLine ("Thread dump failed: " ++ displayException err)
