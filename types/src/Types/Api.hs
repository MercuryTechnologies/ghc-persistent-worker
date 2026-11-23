{-# LANGUAGE NoFieldSelectors #-}

module Types.Api where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Binary (Binary)
import Data.Fixed (Pico)
import Data.Map (Map)
import Data.String (IsString)
import qualified Data.Text as Text
import Data.Text (Text, unpack)
import Data.Word (Word64)
import qualified GHC
import GHC.Generics (Generic)
import GHC.Unit (
  Definite (..),
  GenUnit (RealUnit),
  Module,
  UnitId,
  mkModule,
  mkModuleName,
  moduleName,
  moduleNameString,
  moduleUnitId,
  stringToUnitId,
  unitIdString,
  )
import Types.Settings (Settings)
import qualified Types.Target as Worker
import Types.Target (ModuleTarget (..), TargetSpec, UnitTarget (..))

newtype UnitName =
  UnitName { text :: Text }
  deriving stock (Eq, Show)
  deriving newtype (IsString, Ord, Binary, FromJSON, ToJSON)

fromUnitId :: UnitId -> UnitName
fromUnitId name =
  UnitName (Text.pack (unitIdString name))

toUnitId :: UnitName -> UnitId
toUnitId name =
  stringToUnitId (Text.unpack name.text)

newtype ModuleName =
  ModuleName { text :: Text }
  deriving stock (Eq, Show)
  deriving newtype (IsString, Ord, Binary, FromJSON, ToJSON)

-- | Identifier for an executor (subprocess for bytecode execution).
newtype ExecutorId =
  ExecutorId { text :: Text }
  deriving stock (Eq, Ord, Show)
  deriving newtype (IsString, Binary, FromJSON, ToJSON)

fromGhcModuleName :: GHC.ModuleName -> ModuleName
fromGhcModuleName name =
  ModuleName (Text.pack (moduleNameString name))

toGhcModuleName :: ModuleName -> GHC.ModuleName
toGhcModuleName name =
  mkModuleName (Text.unpack name.text)

data HomeModule =
  HomeModule {
    unit :: UnitName,
    name :: ModuleName
  }
  deriving stock (Eq, Show, Ord, Generic)
  deriving anyclass (Binary, FromJSON, ToJSON)

homeModuleFromGhc :: Module -> HomeModule
homeModuleFromGhc module_ =
  HomeModule {
    unit = fromUnitId (moduleUnitId module_),
    name = fromGhcModuleName (moduleName module_)
  }

-- | The GHC module of a home module.
homeModuleToGhc :: HomeModule -> Module
homeModuleToGhc home =
  mkModule (RealUnit (Definite (toUnitId home.unit))) (toGhcModuleName home.name)

data UnitSummary =
  UnitSummary {
    name :: UnitName,
    modules :: [ModuleName]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary)

-- | Metadata for tracking the loaded bytecode of a module.
data TrackedBytecode =
  TrackedBytecode {
    key :: HomeModule,
    size :: Int,
    lastAccess :: Int,
    resident :: Bool,
    pendingEviction :: Bool
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, FromJSON, ToJSON)

-- | Specification for selecting build targets by names, especially from the UI.
data Target =
  TargetProject
  |
  TargetUnit { name :: UnitName }
  |
  TargetModule { key :: HomeModule }
  deriving stock (Eq, Show, Ord, Generic)
  deriving anyclass (Binary, FromJSON, ToJSON)

homeModuleMatchTarget :: HomeModule -> Target -> Bool
homeModuleMatchTarget candidate = \case
  TargetProject -> True
  TargetUnit {name} -> candidate.unit == name
  TargetModule {key} -> candidate == key

renderTarget :: Target -> Text
renderTarget = \case
  TargetProject -> "the project"
  TargetUnit {name = UnitName name} -> name
  TargetModule {key = HomeModule {unit = UnitName unit, name = ModuleName name}} -> unit <> ":" <> name

-- | Whether the second target is included in the first.
targetContains :: Target -> Target -> Bool
targetContains = \cases
  TargetProject _ -> True
  TargetUnit {name} TargetUnit {name = candidate} -> name == candidate
  TargetUnit {name} TargetModule {key = candidate} -> name == candidate.unit
  reference candidate -> reference == candidate

targetFromModuleTarget :: ModuleTarget -> Target
targetFromModuleTarget ModuleTarget {module_} =
  TargetModule {key = homeModuleFromGhc module_}

targetFromWorkerSpec :: TargetSpec -> Maybe Target
targetFromWorkerSpec = \case
  Worker.TargetModule target -> Just (targetFromModuleTarget target)
  Worker.TargetModuleInterp target -> Just (targetFromModuleTarget target)
  Worker.TargetUnit UnitTarget {unit} -> Just TargetUnit {name = UnitName (Text.pack (unitIdString unit))}
  _ -> Nothing

-- | RTS memory usage stats.
data MemoryUsage =
  MemoryUsage {
    -- | Total allocated memory, roughly corresponding to what the OS would report.
    allocated :: Word64,
    -- | Size of the memory containing live data, not including the GC's copies or reserved empty memory.
    live :: Word64
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, FromJSON, ToJSON)

memoryUsageZero :: MemoryUsage
memoryUsageZero =
  MemoryUsage {allocated = 0, live = 0}

-- | Status of an executor, for periodic publishing.
data ExecutorStatus =
  ExecutorStatus {
    -- | Current memory usage.
    memory :: MemoryUsage,
    -- | Number of running and queued tasks.
    activeTasks :: Int
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, FromJSON, ToJSON)

-- | Identify a stdio stream for processes.
data OutputStream =
  Stdout
  |
  Stderr
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Binary, FromJSON, ToJSON)

-- | Describe the action that should be performed for a given target in 'TaskTrigger'.
data TaskKind =
  Metadata
  |
  Build { rebuild :: Bool }
  |
  -- | Execute bytecode in eligible modules addressed by the target.
  --
  -- If 'executor' is specified, execute in a subprocess.
  Execute { executor :: Maybe ExecutorId }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, FromJSON, ToJSON)

data TaskTrigger =
  TaskTrigger {
    target :: Target,
    task :: TaskKind
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, FromJSON, ToJSON)

data ApiRequest a where
  TriggerTask :: { trigger :: TaskTrigger } -> ApiRequest ()
  EvictBytecode :: { target :: Target } -> ApiRequest ()
  Clean :: { target :: Target } -> ApiRequest ()
  -- | Terminate an executor subprocess.
  TerminateExecutor :: { executor :: ExecutorId } -> ApiRequest ()

deriving stock instance Eq (ApiRequest a)
deriving stock instance Show (ApiRequest a)

data SomeApiRequest where
  SomeApiRequest :: ToJSON a => ApiRequest a -> SomeApiRequest

instance ToJSON SomeApiRequest where
  toJSON (SomeApiRequest req) = case req of
    TriggerTask {trigger} ->
      tagged "TriggerTask" ["trigger" .= toJSON trigger]
    EvictBytecode {target} ->
      tagged "EvictBytecode" ["target" .= toJSON target]
    Clean {target} ->
      tagged "Clean" ["target" .= toJSON target]
    TerminateExecutor {executor} ->
      tagged "TerminateExecutor" ["executor" .= toJSON executor]
    where
      tagged (tag :: Text) fields = object $ ("tag" .= tag) : fields

instance FromJSON SomeApiRequest where
  parseJSON =
    withObject "ApiRequest" \ o ->
      o .: "tag" >>= \case
        ("TriggerTask" :: Text) -> do
          trigger <- o .: "trigger"
          pure (SomeApiRequest TriggerTask {trigger})
        "EvictByteCode" -> do
          target <- o .: "target"
          pure (SomeApiRequest EvictBytecode {target})
        "Clean" -> do
          target <- o .: "target"
          pure (SomeApiRequest Clean {target})
        "TerminateExecutor" -> do
          executor <- o .: "executor"
          pure (SomeApiRequest TerminateExecutor {executor})
        tag ->
          fail (unpack ("Invalid tag: " <> tag))

data ApiResponse a =
  ApiSuccess { payload :: a }
  |
  ApiFailure { message :: Text }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON, Binary)

newtype RequestId =
  RequestId { number :: Int }
  deriving stock (Eq, Show)
  deriving newtype (Num, Real, Enum, Integral, Ord, FromJSON, ToJSON, Binary)

-- | Events emitted during task execution, to be consumed by clients like the UI.
data Event =
  CompileStart {
    target :: Target,
    debuggable :: Bool,
    -- | For execute tasks, indicate whether the task is run in a subprocess executor.
    process :: Bool,
    requestId :: RequestId
  }
  |
  CompileEnd {
    target :: Target,
    exitCode :: Int,
    stderr :: String,
    -- | For execute tasks, contains the return value of the executed function.
    result :: Maybe String,
    -- | For execute tasks, indicate whether the task was skipped because the module didn't have a 'main' function.
    -- When a target containing multiple modules is executed (e.g. a unit), every module sends such an event, because
    -- the presence of 'main' can only be determined after the task was started.
    -- This field allows ignoring these events.
    noMain :: Bool,
    -- | For execute tasks, contains the maximum memory usage during their runtime.
    maxMemory :: Maybe MemoryUsage,
    requestId :: RequestId
  }
  |
  Stats {
    memory :: Map Text Int,
    cpuNs :: Int,
    gcCpuNs :: Int
  }
  |
  PhaseStart {
    target :: Target,
    phase :: String,
    requestId :: RequestId
  }
  |
  PhaseEnd {
    target :: Target,
    durationMs :: Word,
    requestId :: RequestId
  }
  |
  -- | The project structure at the point when a client connects.
  ProjectStructure { units :: [UnitSummary], settings :: Settings }
  |
  -- | Snapshot of the tracked bytecode, sent after each request and after each eviction request.
  BytecodeSnapshot { entries :: [TrackedBytecode] }
  |
  LogMessage {
    category :: Text,
    level :: Text,
    message :: Text,
    time :: Pico
  }
  |
  -- | Indicates that all scheduled tasks have concluded.
  RequestCompleted { statusMessage :: Text }
  |
  -- | Periodic status of a running executor.
  ExecutorUpdate {
    executor :: ExecutorId,
    pid :: Maybe Int,
    status :: ExecutorStatus
  }
  |
  -- | The executor process has stopped or was terminated.
  ExecutorGone { executor :: ExecutorId }
  |
  -- | A line written to stdout or stderr in an executor process.
  -- If possible, the corresponding task is determined by thread ID.
  ExecutorOutput {
    executor :: ExecutorId,
    task :: Maybe RequestId,
    stream :: OutputStream,
    line :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary)

data Events =
  Events {
    publish :: (RequestId -> Event) -> IO ()
  }

eventsNoop :: Events
eventsNoop =
  Events {
    publish = \ _ -> pure ()
  }

eventsForRequest :: RequestId -> (Event -> IO ()) -> Events
eventsForRequest requestId publish =
  Events {
    publish = \ event -> publish (event requestId)
  }
