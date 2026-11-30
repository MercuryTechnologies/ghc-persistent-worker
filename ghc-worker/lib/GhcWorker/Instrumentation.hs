module GhcWorker.Instrumentation where

import Common.Grpc (GrpcHandler (..))
import Control.Concurrent (MVar, modifyMVar, modifyMVar_, withMVar)
import Control.Concurrent.STM (atomically)
import Control.Exception (bracket_)
import GhcWorker.EventClients (EventClients, publishEvent)
import GhcWorker.Grpc (mkStats, pushBytecodeState)
import Internal.Log (dbg)
import Prelude hiding (log)
import Types.Api (Events (..), RequestId, eventsForRequest, eventsNoop)
import Types.State (WorkerState)

-- | Rudimentary dummy state for instrumentation, counting concurrently compiling sessions.
data WorkerStatus =
  WorkerStatus {
    active :: Int,
    -- | Counter for request IDs, used to associate API events with each other.
    nextRequestId :: RequestId
  }

-- | Obtain a new ID for the current request.
startRequest :: MVar WorkerStatus -> IO RequestId
startRequest var =
  modifyMVar var \ ws@WorkerStatus {nextRequestId} ->
    pure (ws {nextRequestId = nextRequestId + 1}, nextRequestId)

-- | A request handler that is aware of instrumentation.
newtype InstrumentedHandler =
  InstrumentedHandler { create :: Events -> RequestId -> GrpcHandler }

-- | Register a newly started job by incrementing the active job count.
startJob ::
  MVar WorkerStatus ->
  IO ()
startJob var =
  modifyMVar_ var \ ws@WorkerStatus {active} -> do
    let new = active + 1
    dbg ("Starting job, now " ++ show new ++ " active")
    pure ws {active = new}

-- | Decrement the active job count.
finishJob ::
  MVar WorkerStatus ->
  IO ()
finishJob var = do
  modifyMVar_ var \ ws@WorkerStatus {active} -> do
    let new = active - 1
    dbg ("Finishing job, now " ++ show new ++ " active")
    pure ws {active = new}

-- | Run a 'GrpcHandler' with instrumentation enabled.
--
-- This consists of adapting the active job count and sending messages to the gRPC client running the instrumentation
-- app.
-- The handler is initialized by passing 'Hooks' to its constructor function, which contains callbacks for sending
-- additional messages.
withInstrumentation ::
  EventClients ->
  MVar WorkerStatus ->
  MVar WorkerState ->
  InstrumentedHandler ->
  GrpcHandler
withInstrumentation instrChan status stateVar handler =
  GrpcHandler \ commandEnv argv -> do
    bracket_ (startJob status) (finishJob status) do
      requestId <- startRequest status
      let events = eventsForRequest requestId (atomically . publishEvent instrChan)
      result <- (handler.create events requestId).run commandEnv argv
      stats <- withMVar stateVar mkStats
      atomically (publishEvent instrChan stats)
      pushBytecodeState stateVar instrChan
      pure result

-- | Construct a 'GrpcHandler' by passing functioning 'Hooks' to an 'InstrumentedHandler' if the third argument contains
-- 'Just' a message channel, or passing no-op 'Hooks' otherwise.
toGrpcHandler ::
  InstrumentedHandler ->
  MVar WorkerStatus ->
  MVar WorkerState ->
  Maybe EventClients ->
  GrpcHandler
toGrpcHandler createHandler status stateVar = \case
  Nothing -> createHandler.create eventsNoop 0
  Just instrChan -> withInstrumentation instrChan status stateVar createHandler
