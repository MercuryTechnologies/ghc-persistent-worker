module GhcServer.Grpc where

import Common.Grpc (execute, workerMethods)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, readMVar)
import Control.Concurrent.STM (atomically, modifyTVar', readTVar)
import Control.Monad (forever, void, when)
import Data.Aeson (eitherDecodeStrict)
import Data.Aeson qualified as Aeson (encode)
import Data.Binary qualified as Binary (encode)
import Data.ByteString (toStrict)
import Data.ByteString.Lazy qualified as LBS
import Data.Coerce (coerce)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Text (pack)
import GHC (moduleNameString)
import GhcServer.Build (Build (..), awaitBuild, scheduleBatch)
import GhcServer.Data.BuildEnv (BuildEnv (..))
import GhcServer.Data.Request (ScheduleRequest (..), UnitRequest (..))
import GhcServer.Data.Unit (ClientModule (..), Project (..), Unit (..))
import GhcServer.Handler (ServerContext (..), runClean)
import GhcServer.Log (emitEvent)
import GhcWorker.EventClients (EventClients, nextEvent, withEventClient)
import GhcWorker.Grpc qualified as Worker
import Network.GRPC.Common (NextElem (..))
import Network.GRPC.Common.Protobuf (Proto, defMessage, (&), (.~))
import Network.GRPC.Server.Protobuf (ProtobufMethodsOf)
import Network.GRPC.Server.StreamType (Methods)
import Proto.Worker (Encoded, Worker)
import Proto.Worker_Fields qualified as Fields
import qualified Types.Api as TaskKind
import Types.Api (
  ApiRequest (..),
  ApiResponse (..),
  Event (..),
  HomeModule (..),
  ModuleName (..),
  SomeApiRequest (..),
  Target (..),
  TaskKind (..),
  TaskTrigger (..),
  UnitName (..),
  UnitSummary (..),
  )
import Types.Settings (Settings)
import Types.State (WorkerState (settings))

-- | Build a snapshot of the project's units and modules, with the active feature flags.
projectStructureEvent :: Project -> Settings -> Event
projectStructureEvent project settings =
  ProjectStructure {
    units = [UnitSummary {name, modules = [ModuleName (Text.pack (moduleNameString m)) | (m, _) <- unit.modules]} | (name, unit) <- Map.toList project.units],
    settings
  }

-- | Implementation of the 'Events' RPC.
--
-- Streams events from the server's broadcast channel, starting with a project structure snapshot and
-- an RTS stats snapshot.
-- If instrumentation is disabled, the stream ends immediately.
events ::
  Project ->
  MVar WorkerState ->
  Maybe EventClients ->
  (NextElem (Proto Encoded) -> IO ()) ->
  IO ()
events _ _ Nothing callback = callback NoNextElem
events project stateVar (Just clients) callback =
  withEventClient clients \ client -> do
    state <- readMVar stateVar
    send (projectStructureEvent project state.settings)
    send =<< Worker.mkStats state
    forever do
      send =<< atomically (nextEvent client)
  where
    send event =
      callback $ NextElem $
        defMessage & Fields.payload .~ toStrict (Binary.encode event)

targetToUnitRequest :: Project -> Target -> TaskKind -> [(UnitName, UnitRequest)]
targetToUnitRequest project = \cases
  TargetProject kind ->
    [(unit, unitRequest kind) | unit <- Map.keys project.units]
  TargetUnit {name} kind ->
    [(name, unitRequest kind)]
  TargetModule {key = HomeModule {unit, name}} kind ->
    [(unit, moduleRequest name kind)]
  where
    unitRequest = \case
      Metadata -> UnitMetadata
      TaskKind.Build {} -> UnitAll
      Execute {} -> UnitExecute

    moduleRequest name = \case
      Metadata -> UnitMetadata
      TaskKind.Build {} -> UnitModules [ClientModule (coerce name)]
      Execute {} -> UnitExecute

triggerTask ::
  Maybe EventClients ->
  Build ->
  Project ->
  TaskTrigger ->
  IO ()
triggerTask mchan build project TaskTrigger {target, task} = do
  atomically $ modifyTVar' build.inFlight (+ 1)
  scheduleBatch build request
  void $ forkIO do
    _ <- awaitBuild build
    remaining <- atomically do
      modifyTVar' build.inFlight (subtract 1)
      readTVar build.inFlight
    when (remaining == 0) $
      emitEvent mchan (RequestCompleted "All tasks concluded")
  where
    steps = targetToUnitRequest project target task

    request = case task of
      TaskKind.Metadata -> ScheduleRequest {steps, recompile = False, rebuild = False}
      TaskKind.Build rebuild -> ScheduleRequest {steps, recompile = rebuild, rebuild}
      Execute {} -> ScheduleRequest {steps = map toExecuteStep steps, recompile = False, rebuild = False}

    toExecuteStep (name, unitReq) = (name, executeVariant unitReq)

    executeVariant = \case
      UnitModules mods -> UnitExecuteModules mods
      _ -> UnitExecute

-- | Dispatch a decoded command to its handler.
runCommand ::
  Maybe EventClients ->
  Build ->
  BuildEnv ->
  Project ->
  ApiRequest a ->
  IO (ApiResponse a)
runCommand mchan build env project = \case
  TriggerTask trigger -> ApiSuccess () <$ triggerTask mchan build project trigger
  EvictBytecode _ -> pure (ApiFailure "Evicting bytecode not supported")
  Clean target -> runClean build env target
  ToggleFeature {feature} -> ApiSuccess () <$ Worker.toggleFeature env.stateVar feature
  TerminateExecutor {} -> pure (ApiFailure "The server does not manage executors.")

-- | Implementation of the 'Api' RPC.
--
-- Decodes the command from the JSON payload, runs it and encodes the response.
handleApi ::
  (forall a . ApiRequest a -> IO (ApiResponse a)) ->
  Proto Encoded ->
  IO (Proto Encoded)
handleApi run req = do
  resp <- case eitherDecodeStrict req.payload of
    Left err ->
      pure (Aeson.encode (ApiFailure @() ("handleApi: failed to decode payload: " <> pack err)))
    Right (SomeApiRequest cmd) -> Aeson.encode <$> run cmd
  pure (defMessage & Fields.payload .~ LBS.toStrict resp)

-- | Assemble the gRPC 'Methods' for the 'Worker' service.
serverMethods :: ServerContext -> Methods IO (ProtobufMethodsOf Worker)
serverMethods ctx =
  workerMethods
    (handleApi (runCommand ctx.buildEnv.instrChan ctx.build ctx.buildEnv ctx.buildEnv.project))
    (events ctx.buildEnv.project ctx.buildEnv.stateVar ctx.buildEnv.instrChan)
    (execute ctx.grpcHandler)
