-- | Diagnostics for requests that never finish: a table of the requests in flight, and tracing of
-- the waits on and holds of the worker state lock.
--
-- Unlike the per-request log, which is written only when a request finishes, the lines here go
-- straight to stderr, so a hung request leaves a trace.
--
-- The table is global, so that the places that take the lock can find the current request
-- without a change to their signatures, and so that a signal handler can print it.
module Internal.Diagnostics (
  InFlight (..),
  workerUptime,
  diagLine,
  beginRequest,
  endRequest,
  describeRequest,
  describeTarget,
  setPhase,
  requestOfThread,
  inFlightRequests,
  renderInFlight,
  modifyMVarTraced,
  modifyMVarTraced_,
  withMVarTraced,
  installSigQuitHandler,
  restoreSigQuitHandler,
) where

import Control.Concurrent (MVar, ThreadId, modifyMVar, myThreadId)
import Control.Exception (onException)
import Control.Monad (void)
import Data.Foldable (traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Clock (getMonotonicTime)
import GHC.Conc (labelThread)
import Numeric (showFFloat)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Signals (Handler (Catch), installHandler, sigQUIT)

-- | A request that the worker has received and not yet answered.
data InFlight =
  InFlight {
    number :: Int,
    thread :: ThreadId,
    mode :: Text,
    target :: Text,
    -- | What the request is doing now, such as waiting for the state lock at a site.
    phase :: Text,
    -- | The lock sites whose lock the request holds, innermost first.
    held :: [Text],
    -- | Time of receipt, in seconds of 'workerUptime'.
    started :: Double
  }

data Registry =
  Registry {
    requests :: Map Int InFlight,
    threads :: Map ThreadId Int,
    next :: Int
  }

registry :: IORef Registry
registry = unsafePerformIO (newIORef Registry {requests = Map.empty, threads = Map.empty, next = 0})
{-# NOINLINE registry #-}

startTime :: IORef (Maybe Double)
startTime = unsafePerformIO (newIORef Nothing)
{-# NOINLINE startTime #-}

-- | Seconds since the first call, which the worker makes at startup.
workerUptime :: IO Double
workerUptime = do
  now <- getMonotonicTime
  readIORef startTime >>= \case
    Just start -> pure (now - start)
    Nothing -> 0 <$ writeIORef startTime (Just now)

showSeconds :: Double -> String
showSeconds s = showFFloat (Just 3) s "s"

-- | Write a line to stderr at once, prefixed with the worker's uptime.
diagLine :: String -> IO ()
diagLine msg = do
  t <- workerUptime
  hPutStrLn stderr ("[ghc-worker " ++ showSeconds t ++ "] " ++ msg)

-- | The request that the given thread is serving.
requestOfThread :: ThreadId -> IO (Maybe Int)
requestOfThread tid = Map.lookup tid . (.threads) <$> readIORef registry

-- | Register a new request served by the current thread, label the thread with its number, and
-- return the number.
beginRequest :: IO Int
beginRequest = do
  tid <- myThreadId
  started <- workerUptime
  number <- atomicModifyIORef' registry \ r ->
    let
      number = r.next
      entry = InFlight {
        number,
        thread = tid,
        mode = "?",
        target = "?",
        phase = "received",
        held = [],
        started
      }
      new = r {
        requests = Map.insert number entry r.requests,
        threads = Map.insert tid number r.threads,
        next = number + 1
      }
    in (new, number)
  number <$ labelThread tid ("request " ++ show number)

-- | Remove a request from the table.
endRequest :: Int -> IO ()
endRequest number =
  atomicModifyIORef' registry \ r ->
    case Map.lookup number r.requests of
      Just entry ->
        let
          requests = Map.delete number r.requests
          threads = Map.delete entry.thread r.threads
        in (r {requests, threads}, ())
      Nothing -> (r, ())

-- | Change the current thread's request, if it serves one, and return its number.
modifyCurrent :: (InFlight -> InFlight) -> IO (Maybe InFlight)
modifyCurrent f = do
  tid <- myThreadId
  atomicModifyIORef' registry \ r ->
    case Map.lookup tid r.threads >>= \ number -> Map.lookup number r.requests of
      Just entry ->
        let new = f entry
        in (r {requests = Map.insert new.number new r.requests}, Just new)
      Nothing -> (r, Nothing)

labelCurrent :: InFlight -> IO ()
labelCurrent entry =
  labelThread entry.thread $
    unwords ["request", show entry.number, Text.unpack entry.mode, Text.unpack entry.target]

-- | Record the mode and target of the current thread's request, and add them to the thread's label.
describeRequest :: Text -> Text -> IO ()
describeRequest mode target =
  modifyCurrent (\ e -> e {mode, target, phase = mode}) >>= mapM_ \ entry -> do
    labelCurrent entry
    diagLine (unwords ["request", show entry.number, Text.unpack mode, Text.unpack target])

-- | Record the target of the current thread's request, once the request has determined it.
describeTarget :: Text -> IO ()
describeTarget target =
  modifyCurrent (\ e -> e {target}) >>= mapM_ \ entry -> do
    labelCurrent entry
    diagLine (unwords ["request", show entry.number, "target", Text.unpack target])

-- | Record what the current thread's request is doing.
setPhase :: Text -> IO ()
setPhase phase = () <$ modifyCurrent \ e -> e {phase}

inFlightRequests :: IO [InFlight]
inFlightRequests = sortOn (.number) . Map.elems . (.requests) <$> readIORef registry

-- | The table of requests in flight, given the current uptime.
renderInFlight :: Double -> [InFlight] -> [String]
renderInFlight now entries =
  ("In-flight requests: " ++ show (length entries)) : fmap row entries
  where
    row e =
      unwords [
        "  request", show e.number,
        "|", show e.thread,
        "| for", showSeconds (now - e.started),
        "|", Text.unpack e.mode,
        "|", Text.unpack e.target,
        "| phase:", Text.unpack e.phase,
        "| holding:", if null e.held then "-" else Text.unpack (Text.intercalate ", " e.held)
      ]

lockLine :: Text -> Maybe InFlight -> ThreadId -> String -> IO ()
lockLine site entry tid event =
  diagLine $
    unwords ["lock", Text.unpack site, "request", maybe "-" (show . (.number)) entry, show tid,
      event]

-- | 'modifyMVar' that writes a line to stderr when it waits for the lock, acquires it and releases
-- it, and keeps the current request's phase and held locks in the in-flight table.
--
-- The lock's order and scope are those of 'modifyMVar'.
modifyMVarTraced :: Text -> MVar a -> (a -> IO (a, b)) -> IO b
modifyMVarTraced site var f = do
  tid <- myThreadId
  t0 <- workerUptime
  before <- modifyCurrent id
  _ <- modifyCurrent \ e -> e {phase = "waiting for the state lock at " <> site}
  lockLine site before tid "waiting"
  acquiredAt <- newIORef Nothing
  let
    released event = do
      t2 <- workerUptime
      readIORef acquiredAt >>= \case
        Just t1 -> do
          _ <- modifyCurrent \ e ->
            e {phase = maybe e.phase (.phase) before, held = drop 1 e.held}
          lockLine site before tid (event ++ " hold=" ++ showSeconds (t2 - t1))
        Nothing -> do
          _ <- modifyCurrent \ e -> e {phase = maybe e.phase (.phase) before}
          lockLine site before tid ("stopped waiting by exception wait=" ++ showSeconds (t2 - t0))
  result <- flip onException (released "released by exception") do
    modifyMVar var \ a -> do
      t1 <- workerUptime
      writeIORef acquiredAt (Just t1)
      _ <- modifyCurrent \ e ->
        e {phase = "holding the state lock at " <> site, held = site : e.held}
      lockLine site before tid ("acquired wait=" ++ showSeconds (t1 - t0))
      f a
  result <$ released "released"

-- | 'modifyMVar_' with the tracing of 'modifyMVarTraced'.
modifyMVarTraced_ :: Text -> MVar a -> (a -> IO a) -> IO ()
modifyMVarTraced_ site var f =
  modifyMVarTraced site var \ a -> (, ()) <$> f a

-- | 'withMVar' with the tracing of 'modifyMVarTraced'.
withMVarTraced :: Text -> MVar a -> (a -> IO b) -> IO b
withMVarTraced site var f =
  modifyMVarTraced site var \ a -> (a,) <$> f a

sigQuitAction :: IORef (Maybe (IO ()))
sigQuitAction = unsafePerformIO (newIORef Nothing)
{-# NOINLINE sigQuitAction #-}

-- | Run the action each time the process receives @SIGQUIT@, such as to write a thread dump.
installSigQuitHandler :: IO () -> IO ()
installSigQuitHandler action = do
  writeIORef sigQuitAction (Just action)
  restoreSigQuitHandler

-- | Install the handler of 'installSigQuitHandler' again, if there is one.
--
-- GHC's @withSignalHandlers@, which each session runs in, replaces the @SIGQUIT@ handler while any
-- session runs, with one that interrupts the thread of the session that installed it, and puts the
-- old handler back when no session runs. Without this, a busy worker would not write a dump.
restoreSigQuitHandler :: IO ()
restoreSigQuitHandler =
  readIORef sigQuitAction >>= traverse_ \ action ->
    void (installHandler sigQUIT (Catch action) Nothing)
