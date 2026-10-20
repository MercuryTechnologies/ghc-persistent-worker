{-# LANGUAGE NoFieldSelectors #-}

-- | The abstraction over the channel between a GHC server and an executor process.
module Types.Executor.Transport where

import System.OsPath (OsPath)
import Types.Api (RequestId)
import Types.Executor.Protocol (EvaluationResult, ExecutorEvent, ExecutorRequest, ExecutorTask, ExecutorsError)
import Types.Log (Logger)

-- | How a GHC server reaches an executor: a call per method of the proto service @executor@, given
-- the executor's socket. 'grpcTransport' does it over gRPC.
data ExecutorTransport =
  ExecutorTransport {
    -- | Endpoint @Evaluate@: Evaluate some bytecode specified by the task.
    evaluate :: OsPath -> RequestId -> ExecutorTask -> IO (Either ExecutorsError EvaluationResult),
    -- | Endpoint @Events@: Stream the events published by an executor.
    events :: Logger -> OsPath -> (ExecutorEvent -> IO ()) -> IO ()
  }

-- | Handlers that implement the logic of an executor, which 'serveGrpcExecutor' serves, and an
-- 'ExecutorTransport' calls.
data ExecutorHandlers =
  ExecutorHandlers {
    -- | Handle an @Evaluate@ request.
    evaluate :: ExecutorRequest -> IO EvaluationResult,
    -- | Produce the events of an @Events@ stream by passing them to the callback, until the stream
    -- ends.
    events :: (ExecutorEvent -> IO ()) -> IO ()
  }
