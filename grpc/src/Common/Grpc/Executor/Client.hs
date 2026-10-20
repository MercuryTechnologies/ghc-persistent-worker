-- | An implementation of 'ExecutorTransport' that communicates with a gRPC server over the proto @executor@.
module Common.Grpc.Executor.Client where

import BuckWorkerProto ()
import Common.Grpc.Exception (TransportFailure (..), catchGrpc, failureText, tryGrpc)
import Control.Concurrent (threadDelay)
import Control.Exception (throwIO)
import qualified Data.Aeson as Aeson
import Data.Bifunctor (first)
import Data.ByteString (toStrict)
import Data.Functor ((<&>))
import Data.Text (pack)
import Network.GRPC.Client (Server (..), rpc, withConnection)
import Network.GRPC.Client.StreamType.IO (nonStreaming, serverStreaming)
import Network.GRPC.Common (def)
import Network.GRPC.Common.NextElem (whileNext_)
import Network.GRPC.Common.Protobuf (Protobuf, defMessage, (&), (.~))
import Proto.Executor (Executor)
import qualified Proto.Executor_Fields as Fields
import System.OsPath.Extra (OsPath, fromOsPath)
import Types.Api (RequestId)
import Types.ByteString (fromUtf8)
import Types.Executor.Protocol (
  EvaluationResult,
  ExecutorEvent,
  ExecutorRequest (..),
  ExecutorTask,
  ExecutorsError (..),
  )
import Types.Executor.Transport (ExecutorTransport (..))
import Types.Log (Logger (..))

-- | Send one task to an executor's @Evaluate@ endpoint.
evaluate :: OsPath -> RequestId -> ExecutorTask -> IO (Either ExecutorsError EvaluationResult)
evaluate socket requestId task =
  tryGrpc exchange <&> \case
    Left failure -> Left (executorsError failure)
    Right result -> first (Undecodable . pack) result
  where
    executorsError = \case
      Violation err -> Undecodable err
      failure -> Unreachable (failureText failure)

    exchange =
      withConnection def (ServerUnix (fromOsPath socket)) \ connection ->
        Aeson.eitherDecodeStrict' . (.payload) <$> nonStreaming connection (rpc @(Protobuf Executor "evaluate")) message

    message = defMessage & Fields.payload .~ toStrict (Aeson.encode ExecutorRequest {requestId, task})

stream :: Logger -> OsPath -> (ExecutorEvent -> IO ()) -> IO ()
stream logger socket publish =
  withConnection def (ServerUnix (fromOsPath socket)) \ connection ->
    serverStreaming connection (rpc @(Protobuf Executor "events")) defMessage \ recv ->
      whileNext_ recv \ message ->
        either (decodeError message.payload) publish (Aeson.eitherDecodeStrict' message.payload)
  where
    decodeError payload err =
      logger.info ("Decoding executor event failed: " <> pack err <> " | " <> pack (fromUtf8 payload))

-- | Listen on the streaming endpoint @Events@ and publish each event using the supplied callback.
--
-- The socket file exists slightly before the server accepts connections, so unavailability is retried without limit.
-- The caller is responsible for terminating this action when the server process is gone.
-- Other failures are rethrown.
events :: Logger -> OsPath -> (ExecutorEvent -> IO ()) -> IO ()
events logger socket publish =
  spin
  where
    spin = do
      catchGrpc (stream logger socket publish) \case
        Unavailable _ ->
          threadDelay retryDelay >> events logger socket publish
        failure ->
          throwIO failure

    retryDelay = 100_000

grpcTransport :: ExecutorTransport
grpcTransport = ExecutorTransport {evaluate, events}
