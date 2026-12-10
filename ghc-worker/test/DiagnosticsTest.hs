module DiagnosticsTest where

import Common.Grpc (runGrpcServer, sendRequest, waitPoll)
import Control.Concurrent (MVar, newMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.Async (async, wait, withAsync)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import Data.Int (Int32)
import Data.List (isInfixOf, isPrefixOf)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import GhcWorker.Instrumentation (WorkerStatus (..))
import GhcWorker.Recording (RecordedEvent (..), readRecording, withRecorder)
import GhcWorker.Run (createMethods)
import GhcWorker.ThreadDump (installThreadDumpHandler, threadDumpDir)
import Hedgehog (annotate, assert, failure, (===))
import Internal.State (newState)
import Network.GRPC.Client (Server (..))
import Network.GRPC.Common.Protobuf (defMessage, (&), (.~))
import Proto.Worker_Fields qualified as Fields
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import System.OsPath.Extra (toOsPath)
import System.Posix.Process (getProcessID)
import System.Posix.Signals (raiseSignal, sigQUIT)
import Test.Run (unitTest, withTemp)
import Test.Tasty (DependencyType (AllFinish), TestTree, dependentTestGroup)
import Types.Log (TraceId (..))
import Types.Settings (defaultSettings)
import Types.State (WorkerState)

-- | Run a worker in this process on a socket in the given directory, with its state, until the
-- action finishes.
withWorker :: FilePath -> Maybe FilePath -> (MVar WorkerState -> FilePath -> IO a) -> IO a
withWorker dir record use = do
  state <- newState defaultSettings
  status <- newMVar WorkerStatus {active = 0, nextRequestId = 0}
  withRecorder record \ recorder -> do
    methods <- createMethods defaultSettings state status Nothing recorder
    let socket = dir </> "socket"
    withAsync (runGrpcServer (toOsPath socket) methods) \ _ -> do
      waitPoll (toOsPath socket)
      use state socket

-- | Send a request and return its exit code.
send :: FilePath -> [String] -> IO Int32
send socket argv =
  (.exitCode) <$> sendRequest (ServerUnix socket) (defMessage & Fields.argv .~ (bytes <$> argv))
  where
    bytes = encodeUtf8 . Text.pack

-- | A request that the worker answers quickly with exit code 1, since its arguments don't parse.
invalidRequest :: [String]
invalidRequest = ["--unit"]

-- | A metadata request for a unit of one module, which the worker answers with exit code 0.
metadataRequest :: FilePath -> IO [String]
metadataRequest dir = do
  let src = dir </> "A.hs"
  writeFile src "module A where\n\na :: Int\na = 1\n"
  pure [
    "-M", "-this-unit-id", "unit1", "-hide-all-packages", "-package", "base", "-dynamic",
    "-dep-json=" ++ (dir </> "dep.json"), "-dep-makefile=" ++ (dir </> "dep.make"),
    "-odir", dir, "-hidir", dir, src
    ]

-- | Wait for a file in a directory whose name starts with the prefix.
waitForFile :: FilePath -> String -> IO (Maybe FilePath)
waitForFile dir prefix =
  loop (100 :: Int)
  where
    loop 0 = pure Nothing
    loop n = do
      exists <- doesDirectoryExist dir
      files <- if exists then filter (prefix `isPrefixOf`) <$> listDirectory dir else pure []
      case files of
        f : _ -> pure (Just (dir </> f))
        [] -> threadDelay 100_000 >> loop (n - 1)

test_threadDump :: TestTree
test_threadDump =
  withTemp "thread-dump" \ getDir ->
    unitTest "SIGQUIT writes a thread dump, and the worker keeps serving" do
      dir <- liftIO getDir
      pid <- liftIO getProcessID
      let traceId = TraceId ("thread-dump-test-" ++ show pid)
      dumpDir <- liftIO (threadDumpDir (Just traceId))
      (dump, before, after) <- liftIO $ withWorker dir Nothing \ state socket -> do
        installThreadDumpHandler (Just traceId)
        -- Hold the state lock, so the request blocks while the dump is written.
        held <- takeMVar state
        request <- async (send socket invalidRequest)
        threadDelay 500_000
        raiseSignal sigQUIT
        dumpFile <- waitForFile dumpDir ("threads-" ++ show pid ++ "-")
        dump <- traverse readFile dumpFile
        putMVar state held
        before <- wait request
        after <- send socket =<< metadataRequest dir
        pure (dump, before, after)
      annotate (show dump)
      content <- maybe failure pure dump
      assert ("label: \"request " `isInfixOf` content)
      assert ("status: ThreadBlocked BlockedOnMVar" `isInfixOf` content)
      assert ("In-flight requests: 1" `isInfixOf` content)
      assert ("GhcWorker.GhcHandler." `isInfixOf` content)
      before === 1
      after === 0

test_recordRequests :: TestTree
test_recordRequests =
  withTemp "record-requests" \ getDir ->
    unitTest "--record-requests writes a received and a finished line for each request" do
      dir <- liftIO getDir
      let file = dir </> "requests.jsonl"
      request <- liftIO (metadataRequest dir)
      codes <- liftIO $ withWorker dir (Just file) \ _ socket ->
        traverse (send socket) ([invalidRequest, request] :: [[String]])
      codes === [1, 0]
      events <- liftIO (readRecording file)
      annotate (show events)
      -- The first request is the one 'waitPoll' sends to check that the worker is up, which the
      -- worker answers with an exception.
      let
        received =
          [(i, (argv, Map.null env, null cwd)) | Received {id = i, argv, env, cwd} <- events]
        finished = Map.fromList [(i, exitCode) | Finished {id = i, exitCode} <- events]
      fmap snd received ===
        [([], True, False), (invalidRequest, True, False), (request, True, False)]
      fmap (\ (i, _) -> Map.lookup i finished) received ===
        [Just Nothing, Just (Just 1), Just (Just 0)]
      Map.size finished === 3

test_diagnostics :: TestTree
test_diagnostics =
  dependentTestGroup "diagnostics" AllFinish [
    test_threadDump,
    test_recordRequests
  ]
