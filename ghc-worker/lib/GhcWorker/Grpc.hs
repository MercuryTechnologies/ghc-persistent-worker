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
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (pack)
import GhcWorker.EventClients (EventClients, nextEvent, publishEvent, withEventClient)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import Internal.Cache.Bytecode (residentBcos)
import Network.GRPC.Common (NextElem (..))
import Network.GRPC.Common.Protobuf (Proto, defMessage, (&), (.~))
import Network.GRPC.Server.Protobuf (ProtobufMethodsOf)
import Network.GRPC.Server.StreamType (Methods (..))
import Proto.Worker (Encoded, Worker)
import Proto.Worker_Fields qualified as Fields
import Types.Api (
  ApiRequest (..),
  ApiResponse (..),
  Event (..),
  SomeApiRequest (..),
  Target,
  TaskKind (..),
  TaskTrigger (..),
  TrackedBytecode (..),
  homeModuleFromGhc,
  homeModuleMatchTarget,
  )
import Types.State (WorkerState (..))
import Types.State.BcoCache (BcoCacheEntry (..), BcoCacheState (..))
import Types.State.Make (MakeState (..))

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

-- | Compute cache-tracking info for every module ever tracked in 'BcoCacheState.entries' (current residents and
-- past evictees alike), decorated with whether it has a pending eviction request.
-- Shared by 'getBytecodeState' (RPC response) and 'pushBytecodeState' (pushed event).
bytecodeEntries :: WorkerState -> [TrackedBytecode]
bytecodeEntries state =
  [
    TrackedBytecode {
      key = homeModuleFromGhc m,
      pendingEviction = Set.member m state.make.bcoCache.pendingEvictions,
      ..
    }
    | (m, BcoCacheEntry {..}) <- Map.toList state.make.bcoCache.entries
  ]

-- | Snapshot the historic lazily-loaded bytecode cache for the instrumentation UI.
getBytecodeState :: MVar WorkerState -> IO [TrackedBytecode]
getBytecodeState stateVar = bytecodeEntries <$> readMVar stateVar

-- | Push a snapshot of the bytecode cache (see 'bytecodeEntries') to the instrumentation channel.
-- Called whenever the cache may have changed.
pushBytecodeState :: MVar WorkerState -> EventClients -> IO ()
pushBytecodeState stateVar clients = do
  state <- readMVar stateVar
  atomically (publishEvent clients (BytecodeSnapshot (bytecodeEntries state)))

-- | Apply a bytecode-eviction request to 'WorkerState', recording the matched modules into
-- 'BcoCacheState.pendingEvictions' without pushing any instrumentation event, so it can be used when instrumentation
-- is disabled.
applyEviction :: MVar WorkerState -> Target -> IO ()
applyEviction stateVar target =
  modifyMVar_ stateVar \ state -> do
    let
      targets = Set.filter matches (Map.keysSet (residentBcos state.make))
      bcoCache = state.make.bcoCache {pendingEvictions = state.make.bcoCache.pendingEvictions <> targets}
    pure state {make = state.make {bcoCache}}
  where
    matches m = homeModuleMatchTarget (homeModuleFromGhc m) target

-- | Schedule the eviction of the bytecode matching the target and push the updated bytecode state to the
-- instrumentation channel, if present.
-- The modules are only unloaded when the next compile job's session is stored (see 'Internal.Cache.Bytecode.evictBytecode').
--
-- TODO immediately evict instead of scheduling it
evictBytecode :: MVar WorkerState -> Maybe EventClients -> Target -> IO ()
evictBytecode stateVar chan req = do
  applyEviction stateVar req
  for_ chan (pushBytecodeState stateVar)

-- | Dispatch a single decoded 'ApiRequest' to the appropriate handler.
apiRequest :: Maybe EventClients -> MVar WorkerState -> ApiRequest a -> IO (ApiResponse a)
apiRequest chan stateVar = \case
  TriggerTask trigger ->
    triggerTask trigger
  EvictBytecode req ->
    ApiSuccess () <$ evictBytecode stateVar chan req
  Clean _ ->
    pure (ApiFailure "Cleaning not supported")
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
  workerMethods (api (apiRequest chan stateVar)) (events stateVar chan) (execute handler)
