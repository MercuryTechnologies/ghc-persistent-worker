-- | gRPC server for the proto @executor@, abstracted over request handlers.
module Common.Grpc.Executor.Server where

import BuckWorkerProto ()
import Common.Grpc (runGrpcServer)
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString, toStrict)
import Data.Text (Text, pack)
import Network.GRPC.Common (NextElem (..))
import Network.GRPC.Common.Protobuf (Proto, defMessage, (&), (.~))
import Network.GRPC.Server.Protobuf (ProtobufMethodsOf)
import Network.GRPC.Server.StreamType (Methods, mkNonStreaming, mkServerStreaming, simpleMethods)
import Proto.Executor (Encoded, Executor)
import qualified Proto.Executor_Fields as Fields
import System.OsPath.Extra (OsPath)
import Types.Executor.Protocol (
  EvaluationResult (..),
  ExecutorError (..),
  ExecutorEvent,
  ExecutorRequest,
  executorErrorReport,
  )
import Types.Executor.Transport (ExecutorHandlers (..))

encoded :: ByteString -> Proto Encoded
encoded payload = defMessage & Fields.payload .~ payload

undecodableRequest :: Text -> EvaluationResult
undecodableRequest err =
  EvaluationResult {
    logMessages = [],
    failure = Just (InvalidTask message),
    report = executorErrorReport (InvalidTask message)
  }
  where
    message = "Could not decode the request: " <> err

-- | Decode and dispatch a payload for the method @Evaluate@.
methodEvaluate :: (ExecutorRequest -> IO EvaluationResult) -> Proto Encoded -> IO (Proto Encoded)
methodEvaluate handler request = do
  result <- either (pure . undecodableRequest . pack) handler (Aeson.eitherDecodeStrict' request.payload)
  pure (encoded (toStrict (Aeson.encode result)))

-- | The streaming method @Events@, which publishes the events produced by the supplied action.
methodEvents :: ((ExecutorEvent -> IO ()) -> IO ()) -> (NextElem (Proto Encoded) -> IO ()) -> IO ()
methodEvents events callback =
  events (callback . NextElem . encoded . toStrict . Aeson.encode)

executorMethods :: ExecutorHandlers -> Methods IO (ProtobufMethodsOf Executor)
executorMethods ExecutorHandlers {events, evaluate} =
  simpleMethods
  (mkNonStreaming (methodEvaluate evaluate))
  (mkServerStreaming (const (methodEvents events)))

-- | Serve the @executor@ service on the given socket.
serveGrpcExecutor :: OsPath -> ExecutorHandlers -> IO ()
serveGrpcExecutor socket service =
  runGrpcServer socket (executorMethods service)
