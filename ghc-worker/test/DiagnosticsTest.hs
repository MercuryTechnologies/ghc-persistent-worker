module DiagnosticsTest where

import Common.Grpc (runGrpcServer, sendRequest, waitPoll)
import Control.Concurrent (MVar, newMVar)
import Control.Concurrent.Async (withAsync)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Map.Strict as Map
import Data.Int (Int32)
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import GhcWorker.Instrumentation (WorkerStatus (..))
import GhcWorker.Recording (RecordedEvent (..), readRecording, withRecorder)
import GhcWorker.Run (createMethods)
import Hedgehog (annotate, (===))
import Internal.State (newState)
import Network.GRPC.Client (Server (..))
import Network.GRPC.Common.Protobuf (defMessage, (&), (.~))
import Proto.Worker_Fields qualified as Fields
import System.FilePath ((</>))
import System.OsPath.Extra (toOsPath)
import Test.Run (unitTest, withTemp)
import Test.Tasty (DependencyType (AllFinish), TestTree, dependentTestGroup)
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
    test_recordRequests
  ]
