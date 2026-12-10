{-# LANGUAGE MultiWayIf #-}

-- | Replay a recording of worker requests against fresh workers, many times, to find a hang.
--
-- Each iteration starts a new @ghc-worker --serve@ and sends it the recorded requests.
-- When no request has finished for the stall timeout while some are in flight, the iteration
-- counts as hung: the worker gets @SIGQUIT@ to write a thread dump, its stderr, the dump and the
-- unfinished requests are kept in the iteration's directory, and the worker is killed.
module GhcWorker.Replay (
  ReplayRequest (..),
  Dispatch (..),
  ReplayOptions (..),
  defaultReplayOptions,
  Outcome (..),
  Drift (..),
  IterationResult (..),
  replayRequests,
  shuffleWith,
  runReplay,
  runIteration,
  renderSummary,
  Terminated (..),
  withTermination,
) where

import Common.Grpc (sendRequest, waitPoll)
import Control.Concurrent (myThreadId, threadDelay, throwTo)
import Control.Concurrent.Async (forConcurrently_, replicateConcurrently_, withAsync)
import Control.Concurrent.STM (
  TVar,
  atomically,
  modifyTVar',
  newTVarIO,
  readTVar,
  readTVarIO,
  writeTVar,
  )
import Control.Exception (Exception, SomeException, bracket, displayException, try)
import Control.Monad (when)
import Data.Bits (shiftR, xor)
import Data.Foldable (traverse_)
import Data.Int (Int32)
import Data.List (isPrefixOf, sortOn)
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import GhcWorker.Recording (RecordedEvent (..))
import Network.GRPC.Client (Server (..))
import Network.GRPC.Common.Protobuf (Proto, defMessage, (&), (.~))
import Numeric (showFFloat)
import Proto.Worker (ExecuteCommand)
import Proto.Worker_Fields qualified as Fields
import System.Directory (
  copyFile,
  createDirectoryIfMissing,
  doesDirectoryExist,
  listDirectory,
  removeDirectoryRecursive,
  )
import System.Exit (ExitCode)
import System.FilePath ((</>))
import System.IO (IOMode (..), withFile)
import System.OsPath.Extra (toOsPath)
import System.Posix.Process (getProcessID)
import System.Posix.Signals (
  Handler (Catch),
  Signal,
  installHandler,
  signalProcess,
  sigINT,
  sigKILL,
  sigQUIT,
  sigTERM,
  )
import System.Posix.Types (ProcessID)
import System.Process (
  CreateProcess (..),
  ProcessHandle,
  StdStream (..),
  createProcess,
  getPid,
  getProcessExitCode,
  proc,
  terminateProcess,
  waitForProcess,
  )
import System.Timeout (timeout)

-- | A recorded request, with the exit code the worker answered it with when it was recorded.
data ReplayRequest =
  ReplayRequest {
    id :: Int,
    time :: Double,
    cwd :: FilePath,
    argv :: [String],
    env :: Map String String,
    exitCode :: Maybe Int32
  }
  deriving stock (Eq, Show)

-- | How to send the requests of an iteration.
data Dispatch =
  -- | Send each request at its recorded offset from the first, multiplied by the factor.
  Timed Double
  |
  -- | Keep this many requests in flight, in order.
  Concurrent Int
  deriving stock (Eq, Show)

data ReplayOptions =
  ReplayOptions {
    worker :: FilePath,
    workerArgs :: [String],
    -- | Passed to the worker between @+RTS@ and @-RTS@.
    rtsArgs :: [String],
    iterations :: Int,
    -- | An iteration has hung when no request has finished for this many seconds while some are in
    -- flight.
    stallTimeout :: Double,
    -- | Seconds to wait for the thread dump after sending @SIGQUIT@.
    dumpWait :: Double,
    limit :: Maybe Int,
    dispatch :: Dispatch,
    shuffleSeed :: Maybe Word64,
    out :: FilePath,
    stopOnHang :: Bool,
    -- | Keep the directories of iterations that completed with the recorded exit codes.
    -- Directories of the other iterations are always kept.
    keep :: Bool,
    -- | The worker's working directory, by default the one of the first request.
    cwd :: Maybe FilePath,
    -- | Called with the iteration number and the worker's process id once the worker is up.
    onWorkerStarted :: Int -> ProcessID -> IO ()
  }

defaultReplayOptions :: FilePath -> ReplayOptions
defaultReplayOptions worker =
  ReplayOptions {
    worker,
    workerArgs = [],
    rtsArgs = [],
    iterations = 1,
    stallTimeout = 60,
    dumpWait = 5,
    limit = Nothing,
    dispatch = Timed 1,
    shuffleSeed = Nothing,
    out = "ghc-worker-replay",
    stopOnHang = False,
    keep = False,
    cwd = Nothing,
    onWorkerStarted = \ _ _ -> pure ()
  }

data Outcome =
  Completed
  |
  Hung
  |
  -- | The worker exited before all requests finished.
  Crashed (Maybe ExitCode)
  |
  StartupFailed String
  deriving stock (Eq, Show)

-- | A request whose exit code differs from the recorded one, which means that the replay
-- environment differs from the recorded one.
data Drift =
  Drift {
    id :: Int,
    recorded :: Int32,
    replayed :: Either String Int32
  }
  deriving stock (Eq, Show)

data IterationResult =
  IterationResult {
    iteration :: Int,
    outcome :: Outcome,
    duration :: Double,
    dir :: FilePath,
    unfinished :: [Int],
    drifts :: [Drift]
  }
  deriving stock (Eq, Show)

-- | The requests of a recording in the order they were received, without the empty requests that
-- clients send to poll whether a worker is up.
replayRequests :: [RecordedEvent] -> [ReplayRequest]
replayRequests events =
  sortOn (.time) (mapMaybe request events)
  where
    request = \case
      Received {id = i, time, cwd, argv, env}
        | not (null argv) ->
          Just ReplayRequest {id = i, time, cwd, argv, env, exitCode = Map.lookup i exitCodes}
      _ -> Nothing

    exitCodes = Map.fromList [(i, code) | Finished {id = i, exitCode = Just code} <- events]

-- | A deterministic shuffle, ordering by a hash of the seed and the position.
shuffleWith :: Word64 -> [a] -> [a]
shuffleWith seed xs =
  snd <$> sortOn fst [(mix (seed * 0x9e3779b97f4a7c15 + i), x) | (i, x) <- zip [1 ..] xs]
  where
    -- The finalizer of SplitMix64.
    mix z0 =
      let
        z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
        z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
      in z2 `xor` (z2 `shiftR` 31)

showSeconds :: Double -> String
showSeconds s = showFFloat (Just 1) s "s"

toCommand :: ReplayRequest -> Proto ExecuteCommand
toCommand request =
  defMessage
    & Fields.argv .~ (bytes <$> request.argv)
    & Fields.env .~ (entry <$> Map.toList request.env)
  where
    entry (k, v) = defMessage & Fields.key .~ bytes k & Fields.value .~ bytes v

    bytes = encodeUtf8 . Text.pack

-- | The progress of an iteration's requests.
data Progress =
  Progress {
    inFlight :: Map Int Double,
    finished :: Map Int (Either String Int32),
    -- | The last time a request finished, or a request was sent while none was in flight.
    lastProgress :: Double
  }

-- | Send a request and record its result.
sendTracked :: FilePath -> TVar Progress -> ReplayRequest -> IO ()
sendTracked socket progress request = do
  now <- getMonotonicTime
  atomically $ modifyTVar' progress \ p ->
    p {
      inFlight = Map.insert request.id now p.inFlight,
      lastProgress = if Map.null p.inFlight then now else p.lastProgress
    }
  result <- try (sendRequest (ServerUnix socket) (toCommand request))
  done <- getMonotonicTime
  let code = either (\ (e :: SomeException) -> Left (displayException e)) (Right . (.exitCode)) $
        result
  atomically $ modifyTVar' progress \ p ->
    p {
      inFlight = Map.delete request.id p.inFlight,
      finished = Map.insert request.id code p.finished,
      lastProgress = done
    }

-- | Send all requests as the dispatch mode says.
dispatchAll :: Dispatch -> FilePath -> TVar Progress -> [ReplayRequest] -> IO ()
dispatchAll mode socket progress requests =
  case mode of
    Concurrent n -> do
      queue <- newTVarIO requests
      let
        next = atomically do
          readTVar queue >>= \case
            [] -> pure Nothing
            r : rest -> Just r <$ writeTVar queue rest
        loop = next >>= traverse_ \ r -> sendTracked socket progress r >> loop
      replicateConcurrently_ (max 1 n) loop
    Timed factor -> do
      start <- getMonotonicTime
      let
        first = case fmap (.time) requests of
          [] -> 0
          times -> minimum times
        slots = sortOn id (fmap (\ r -> (r.time - first) * factor) requests)
      forConcurrently_ (zip slots requests) \ (offset, r) -> do
        now <- getMonotonicTime
        let wait = start + offset - now
        when (wait > 0) (threadDelay (round (wait * 1e6)))
        sendTracked socket progress r

signal :: Signal -> ProcessHandle -> IO ()
signal sig ph =
  getPid ph >>= traverse_ \ pid ->
    try @SomeException (signalProcess sig pid) >>= either (const (pure ())) pure

-- | Stop a worker, killing it if it doesn't exit on @SIGTERM@ within a few seconds.
stopWorker :: ProcessHandle -> IO ()
stopWorker ph = do
  terminateProcess ph
  timeout 5_000_000 (waitForProcess ph) >>= \case
    Just _ -> pure ()
    Nothing -> signal sigKILL ph >> () <$ waitForProcess ph

-- | Copy the worker's thread dumps from its log directory to the iteration's directory.
-- The worker names its log directory after the trace id it takes from the socket path.
copyDumps :: String -> ProcessID -> FilePath -> IO [FilePath]
copyDumps traceId pid dir = do
  let logDir = "/tmp/ghc-persistent-worker/log" </> traceId
  exists <- doesDirectoryExist logDir
  let isDump = (("threads-" ++ show pid ++ "-") `isPrefixOf`)
  files <- if exists then filter isDump <$> listDirectory logDir else pure []
  for files \ f -> (dir </> f) <$ copyFile (logDir </> f) (dir </> f)
  where
    for = flip traverse

writeUnfinished :: FilePath -> Double -> Map Int ReplayRequest -> Map Int Double -> IO ()
writeUnfinished path now requests inFlight =
  writeFile path $ unlines $
    [ unwords
        ["request", show i, "in flight for", showSeconds (now - sent), "argv:", unwords r.argv]
    | (i, sent) <- Map.toList inFlight
    , Just r <- [Map.lookup i requests]
    ]

-- | Run one iteration: start a worker, send it the requests, and wait for them or a stall.
runIteration :: ReplayOptions -> [ReplayRequest] -> Int -> IO IterationResult
runIteration options requests n = do
  createDirectoryIfMissing True dir
  base <- getMonotonicTime
  self <- getProcessID
  -- Unique among the replays that run at the same time, so that their sockets and dumps don't mix.
  let traceId = "replay" ++ show self ++ "_" ++ show (round (base * 1000) :: Integer)
      socketDir = "/tmp/ghc-worker-replay" </> (traceId ++ "-" ++ show n)
      socket = socketDir </> "socket"
  createDirectoryIfMissing True socketDir
  start <- getMonotonicTime
  result <- withFile (dir </> "worker.stderr") WriteMode \ errHandle -> do
    let
      rts = if null options.rtsArgs then [] else ["+RTS"] ++ options.rtsArgs ++ ["-RTS"]
      process = (proc options.worker (options.workerArgs ++ rts ++ ["--serve", socket])) {
        cwd = Just workerCwd,
        std_in = NoStream,
        std_out = UseHandle errHandle,
        std_err = UseHandle errHandle
      }
    bracket (createProcess process) (\ (_, _, _, ph) -> stopWorker ph) \ (_, _, _, ph) ->
      try (waitPoll (toOsPath socket)) >>= \case
        Left (err :: SomeException) ->
          pure (StartupFailed (displayException err), [], [])
        Right () -> do
          pid <- getPid ph
          traverse_ (options.onWorkerStarted n) pid
          progress <- newTVarIO $
            Progress {inFlight = Map.empty, finished = Map.empty, lastProgress = start}
          withAsync (dispatchAll options.dispatch socket progress requests) \ _ ->
            watch ph pid traceId progress
  end <- getMonotonicTime
  let (outcome, unfinished, drifts) = result
  removeDirectoryRecursive socketDir `catchAll` pure ()
  when (outcome == Completed && null drifts && not options.keep) do
    removeDirectoryRecursive dir `catchAll` pure ()
  pure IterationResult {iteration = n, outcome, duration = end - start, dir, unfinished, drifts}
  where
    dir = options.out </> ("iter-" ++ show n)

    workerCwd = fromMaybe "." (options.cwd <|> ((.cwd) <$> take1 requests))

    take1 = \case
      r : _ -> Just r
      [] -> Nothing

    byId = Map.fromList [(r.id, r) | r <- requests]

    driftsOf finished =
      [ Drift {id = i, recorded, replayed}
      | (i, replayed) <- Map.toList finished
      , Just ReplayRequest {exitCode = Just recorded} <- [Map.lookup i byId]
      , replayed /= Right recorded
      ]

    watch ph pid traceId progress = do
      threadDelay 200_000
      now <- getMonotonicTime
      p <- readTVarIO progress
      exited <- getProcessExitCode ph
      let drifts = driftsOf p.finished
      if
        | Map.size p.finished == length requests ->
          pure (Completed, [], drifts)
        | Just code <- exited -> do
          -- Let the clients notice the closed connection.
          threadDelay 1_000_000
          p' <- readTVarIO progress
          pure (Crashed (Just code), Map.keys p'.inFlight, driftsOf p'.finished)
        | not (Map.null p.inFlight) && now - p.lastProgress > options.stallTimeout -> do
          signal sigQUIT ph
          threadDelay (round (options.dumpWait * 1e6))
          traverse_ (\ i -> copyDumps traceId i dir) pid
          writeUnfinished (dir </> "unfinished.txt") now byId p.inFlight
          signal sigKILL ph
          pure (Hung, Map.keys p.inFlight, drifts)
        | otherwise ->
          watch ph pid traceId progress

    catchAll :: IO () -> IO () -> IO ()
    catchAll ma handler = try @SomeException ma >>= either (const handler) pure

    a <|> b = maybe b Just a

-- | The replay received this signal, @SIGTERM@ or @SIGINT@.
newtype Terminated = Terminated Signal
  deriving stock (Show)

instance Exception Terminated

-- | Run the action with @SIGTERM@ and @SIGINT@ turned into 'Terminated' in the calling thread.
-- The exception unwinds the iteration, whose bracket then stops its worker. Without this,
-- @SIGTERM@ ends the replay at once and leaves the worker running.
withTermination :: IO a -> IO a
withTermination action = do
  self <- myThreadId
  let install sig = installHandler sig (Catch (throwTo self (Terminated sig))) Nothing
  bracket
    ((,) <$> install sigTERM <*> install sigINT)
    (\ (term, int) -> installHandler sigTERM term Nothing >> installHandler sigINT int Nothing)
    (const action)

-- | Run the iterations, stopping after a hang if the options say so.
runReplay :: ReplayOptions -> [RecordedEvent] -> IO [IterationResult]
runReplay options events =
  loop 1
  where
    loop n
      | n > options.iterations = pure []
      | otherwise = do
        result <- runIteration options requests n
        putStrLn (renderIteration result)
        if result.outcome == Hung && options.stopOnHang
        then pure [result]
        else (result :) <$> loop (n + 1)

    requests =
      maybe id take options.limit $
      maybe id shuffleWith options.shuffleSeed $
      replayRequests events

renderIteration :: IterationResult -> String
renderIteration r =
  unwords $
    ["iteration", show r.iteration, show r.outcome, showSeconds r.duration]
    ++ (if null r.unfinished then [] else ["unfinished:", show r.unfinished, "in", r.dir])
    ++ (
      if null r.drifts
      then []
      else [
        show (length r.drifts),
        "exit codes differ from the recording:",
        show (map (.id) r.drifts),
        "in",
        r.dir
      ])

-- | A summary of all iterations, with the requests whose exit codes differ from the recording.
renderSummary :: [IterationResult] -> String
renderSummary results =
  unlines $
    [
      "Iterations: " ++ show (length results),
      "Hangs: " ++ show (count Hung),
      "Crashes: " ++ show (length [() | IterationResult {outcome = Crashed _} <- results]),
      "Startup failures: " ++
        show (length [() | IterationResult {outcome = StartupFailed _} <- results]),
      "Duration per iteration: " ++ durations
    ]
    ++ concatMap drift results
  where
    count o = length (filter (\ r -> r.outcome == o) results)

    durations = case fmap (.duration) results of
      [] -> "-"
      ds ->
        "min " ++ showSeconds (minimum ds)
        ++ ", mean " ++ showSeconds (sum ds / fromIntegral (length ds))
        ++ ", max " ++ showSeconds (maximum ds)

    drift r =
      [ "  iteration " ++ show r.iteration ++ ": request " ++ show d.id
        ++ " exit " ++ show d.replayed
        ++ ", recorded " ++ show d.recorded
      | d <- r.drifts
      ]
