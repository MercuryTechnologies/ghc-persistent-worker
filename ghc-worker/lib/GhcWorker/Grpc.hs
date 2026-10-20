module GhcWorker.Grpc where

import BuckWorkerProto ()
import Common.Grpc (GrpcHandler, execute, workerMethods)
import Control.Concurrent.STM (atomically)
import Control.Concurrent.MVar (MVar, modifyMVar_, readMVar)
import Control.Monad (forever)
import Data.Aeson (eitherDecodeStrict, encode)
import Data.Binary qualified as Binary
import Data.ByteString (toStrict)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text (pack)
import GhcWorker.EventClients (EventClients, nextEvent, withEventClient)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import Network.GRPC.Common (NextElem (..))
import Network.GRPC.Common.Protobuf (Proto, defMessage, (&), (.~))
import Network.GRPC.Server.Protobuf (ProtobufMethodsOf)
import Network.GRPC.Server.StreamType (Methods (..))
import Proto.Worker (Encoded, Worker)
import Proto.Worker_Fields qualified as Fields
import Types.Api (ApiRequest (..), ApiResponse (..), Event (..), SomeApiRequest (..), TaskKind (..), TaskTrigger (..))
import Types.FeatureFlags (Feature (..))
import Types.Settings (toggleFlag)
import qualified Types.State as State
import Types.State (WorkerState (..))

-- | Fetch statistics about the current state of the RTS for instrumentation.
mkStats :: WorkerState -> IO Event
mkStats _ = do
  s <- getRTSStats
  pure $
    Stats
      { memory = Map.fromList
          [ ("Total", fromIntegral s.gc.gcdetails_mem_in_use_bytes)
          ]
      , gcCpuNs = fromIntegral s.gc_cpu_ns
      , cpuNs = fromIntegral s.cpu_ns
      }

-- | Implementation of the streaming @Events@ method: each consumer is an 'EventClients' client
-- with a bounded queue of its own, subscribed for as long as its stream lasts.
events ::
  MVar WorkerState ->
  Maybe EventClients ->
  (NextElem (Proto Encoded) -> IO ()) ->
  IO ()
events _ Nothing callback = callback NoNextElem
events stateVar (Just clients) callback =
  withEventClient clients \ client -> do
    state <- readMVar stateVar
    stats <- mkStats state
    send stats
    forever do
      send =<< atomically (nextEvent client)
  where
    send event =
      callback $ NextElem $
        defMessage
          & Fields.payload .~ toStrict (Binary.encode event)

triggerTask :: TaskTrigger -> IO (ApiResponse a)
triggerTask = \case
  TaskTrigger {task = Metadata} ->
    pure (ApiFailure "Cannot trigger metadata")
  TaskTrigger {task = Build _rebuild} ->
    pure (ApiFailure "Cannot trigger build")
  TaskTrigger {task = Execute {}} ->
    pure (ApiFailure "Cannot trigger execute")

-- | Toggle a 'Feature' in 'WorkerState'.
toggleFeature :: MVar WorkerState -> Feature -> IO ()
toggleFeature stateVar feature =
  modifyMVar_ stateVar \ state -> pure state {State.settings = toggleFlag feature state.settings}

-- | Dispatch a single decoded 'Command' to the appropriate handler, producing the 'Response'
-- to be JSON-encoded back into the @Send@ RPC's 'Instr.CommandResponse'.
apiRequest ::
  MVar WorkerState ->
  ApiRequest a ->
  IO (ApiResponse a)
apiRequest stateVar = \case
  TriggerTask trigger ->
    triggerTask trigger
  EvictBytecode _ ->
    pure (ApiFailure "Evicting bytecode not supported")
  Clean _ ->
    pure (ApiFailure "Cleaning not supported")
  ToggleFeature {feature} ->
    ApiSuccess () <$ toggleFeature stateVar feature
  TerminateExecutor {} ->
    pure (ApiFailure "Executor subprocesses not supported by this worker")

-- | Implementation of the @Api@ method.
api ::
  (forall a . ApiRequest a -> IO (ApiResponse a)) ->
  Proto Encoded ->
  IO (Proto Encoded)
api run req = do
  resp <- case eitherDecodeStrict req.payload of
    Left err -> do
      pure (encode (ApiFailure @() ("api: failed to decode payload: " <> pack err)))
    Right (SomeApiRequest cmd) -> encode <$> run cmd
  pure (defMessage & Fields.payload .~ LBS.toStrict resp)

-- | Server methods for the @worker@ proto.
ghcMethods ::
  MVar WorkerState ->
  Maybe EventClients ->
  GrpcHandler ->
  Methods IO (ProtobufMethodsOf Worker)
ghcMethods stateVar chan handler =
  workerMethods (api (apiRequest stateVar)) (events stateVar chan) (execute handler)
