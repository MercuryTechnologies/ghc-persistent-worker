{-# language PatternSynonyms #-}
{-# language ViewPatterns #-}

-- | Classification of the exceptions that a @grapesy@ client call can throw.
module Common.Grpc.Exception where

import Control.Exception (Exception (..), IOException, SomeException, catchJust, tryJust)
import Data.Text (Text, pack)
import Network.GRPC.Client (CallSetupFailure, ServerDisconnected)
import Network.GRPC.Common (GrpcError (..), GrpcException (..), SomeProtocolException)

-- | The ways in which a client call can fail, as opposed to a failure of the evaluation itself.
data TransportFailure =
  -- | Connection failed or aborted.
  Unavailable Text
  |
  -- | The server answered with a gRPC error.
  Rejected Text
  |
  -- | Client error.
  Violation Text
  deriving stock (Eq, Show)
  deriving anyclass (Exception)

failureText :: TransportFailure -> Text
failureText = \case
  Unavailable message -> message
  Rejected message -> message
  Violation message -> message

-- | All interesting exceptions thrown by @grapesy@.
classifyFailure :: SomeException -> Maybe TransportFailure
classifyFailure exception
  | Just (_ :: IOException) <- fromException exception = Just (Unavailable message)
  | Just (_ :: ServerDisconnected) <- fromException exception = Just (Unavailable message)
  | Just GrpcException {grpcError = GrpcUnavailable} <- fromException exception = Just (Unavailable message)
  | Just (_ :: GrpcException) <- fromException exception = Just (Rejected message)
  | Just (_ :: SomeProtocolException) <- fromException exception = Just (Violation message)
  | Just (_ :: CallSetupFailure) <- fromException exception = Just (Violation message)
  | otherwise = Nothing
  where
    message = pack (displayException exception)

-- | Run an action, catching @grapesy@ exceptions.
tryGrpc :: IO a -> IO (Either TransportFailure a)
tryGrpc = tryJust classifyFailure

-- | Run an action, catching @grapesy@ exceptions.
catchGrpc :: IO a -> (TransportFailure -> IO a) -> IO a
catchGrpc = catchJust classifyFailure
