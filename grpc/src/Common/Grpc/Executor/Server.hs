-- | gRPC server for the proto @executor@, abstracted over request handlers.
module Common.Grpc.Executor.Server where

import BuckWorkerProto ()
import Common.Grpc (runGrpcServer)
import Control.Exception (throwIO)
import qualified Data.Aeson as Aeson
import Data.ByteString (ByteString, toStrict)
import Data.Text (Text, pack)
import Network.GRPC.Common (GrpcError (..), GrpcException (..), NextElem (..))
import Network.GRPC.Common.Protobuf (Proto, defMessage, (&), (.~))
import Network.GRPC.Server.Protobuf (ProtobufMethodsOf)
import Network.GRPC.Server.StreamType (Methods, mkNonStreaming, mkServerStreaming, simpleMethods)
import Proto.Executor (Encoded, Executor)
import qualified Proto.Executor_Fields as Fields
import System.OsPath.Extra (OsPath)
import Types.Api (RequestId)
import Types.Executor.Protocol (
  ExecutorEvent,
  ExecutorRequest (..),
  ExecutorTask,
  SomeExecutorTask (..),
  withResultCodec,
  )
import Types.Executor.Transport (ExecutorHandlers (..))

encoded :: ByteString -> Proto Encoded
encoded payload = defMessage & Fields.payload .~ payload

-- | Reject a payload that is not a valid request.
undecodableRequest :: Text -> IO a
undecodableRequest err =
  throwIO GrpcException {
    grpcError = GrpcInvalidArgument,
    grpcErrorMessage = Just ("Could not decode the request: " <> err),
    grpcErrorMetadata = [],
    grpcErrorDetails = Nothing
  }

-- | Decode and dispatch a payload for the method @Evaluate@.
methodEvaluate ::
  (forall a . RequestId -> ExecutorTask a -> IO a) ->
  Proto Encoded ->
  IO (Proto Encoded)
methodEvaluate handler request =
  case Aeson.eitherDecodeStrict' request.payload of
    Left err -> undecodableRequest (pack err)
    Right ExecutorRequest {requestId, task = SomeExecutorTask task} ->
      withResultCodec task do
        result <- handler requestId task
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
