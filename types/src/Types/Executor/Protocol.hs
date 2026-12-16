-- | The wire protocol between a GHC server and an executor subprocess.
module Types.Executor.Protocol where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, object, withObject, (.:), (.=))
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import GHC.Generics (Generic)
import Types.Api (ExecutorStatus, HomeModule, OutputStream, RequestId)
import Types.Evaluation.Args (EvaluationArgs)
import Types.Evaluation.Gbc (GbcEvaluation)
import Types.Evaluation.Report (EvalReport, evalAborted)
import Types.Text (showText)

-- | What an executor is asked to do, indexed by the type of its result.
data ExecutorTask a where
  -- | Evaluate an expression by loading its dependencies into the executor's home package table.
  EvaluateHpt :: EvaluationArgs -> ExecutorTask EvaluationResult
  -- | Load precompiled bytecode sent by the worker and run an entry point.
  EvaluateGbc :: GbcEvaluation -> ExecutorTask EvaluationResult
  -- | Evict modules from the loader state.
  EvictModules :: NonEmpty HomeModule -> ExecutorTask EvictionResult

deriving stock instance Eq (ExecutorTask a)
deriving stock instance Show (ExecutorTask a)

-- | The result of evicting modules from an executor.
data EvictionResult =
  Evicted
  |
  -- | The bytecode couldn't be unloaded.
  EvictionFailure Text
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Convert the outcome of unloading to the protocol's result.
evictionResult :: Either Text () -> EvictionResult
evictionResult = either EvictionFailure (const Evicted)

-- | Provide the instances needed to transmit the result of a task.
withResultCodec :: ExecutorTask a -> ((ToJSON a, FromJSON a) => r) -> r
withResultCodec = \case
  EvaluateHpt _ -> \ r -> r
  EvaluateGbc _ -> \ r -> r
  EvictModules _ -> \ r -> r

-- | Record the output captured during a task in its result, if the result has a place for it.
withCaptured :: Captured -> ExecutorTask a -> a -> a
withCaptured captured = \case
  EvaluateHpt _ -> \ result -> result {captured}
  EvaluateGbc _ -> \ result -> result {captured}
  EvictModules _ -> id

-- | A task with its result type hidden, for the wire.
data SomeExecutorTask where
  SomeExecutorTask :: ExecutorTask a -> SomeExecutorTask

deriving stock instance Show SomeExecutorTask

tagged :: ToJSON a => Text -> a -> Value
tagged tag contents =
  object ["tag" .= tag, "contents" .= contents]

instance ToJSON SomeExecutorTask where
  toJSON (SomeExecutorTask task) = case task of
    EvaluateHpt args -> tagged "EvaluateHpt" args
    EvaluateGbc args -> tagged "EvaluateGbc" args
    EvictModules modules -> tagged "EvictModules" modules

instance FromJSON SomeExecutorTask where
  parseJSON =
    withObject "ExecutorTask" \ o ->
      o .: "tag" >>= \case
        ("EvaluateHpt" :: Text) -> SomeExecutorTask . EvaluateHpt <$> o .: "contents"
        "EvaluateGbc" -> SomeExecutorTask . EvaluateGbc <$> o .: "contents"
        "EvictModules" -> SomeExecutorTask . EvictModules <$> o .: "contents"
        tag -> fail ("Invalid executor task: " <> show tag)

-- | The payload of the @Evaluate@ method of the gRPC service @executor@.
data ExecutorRequest =
  ExecutorRequest {
    requestId :: RequestId,
    task :: SomeExecutorTask
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | A line written to stdio by an executor process.
-- If possible, the corresponding task is determined by thread ID.
data OutputLine =
  OutputLine {
    task :: Maybe RequestId,
    stream :: OutputStream,
    line :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | The payload of the streaming @Events@ method of the gRPC service @executor@.
data ExecutorEvent =
  StatusEvent ExecutorStatus
  |
  OutputEvent OutputLine
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Reasons for which an executor couldn't start a task.
data ExecutorError =
  -- | Invalid task metadata, either task payload or CLI args.
  InvalidTask Text
  |
  -- | The unit's cache file exists but could not be read.
  CacheUnreadable Text
  |
  -- | The unit has no cache on disk, so its module map cannot be restored.
  CacheMissing
  |
  -- | The executor doesn't implement this kind of task.
  Unsupported Text
  |
  -- | The bytecode couldn't be loaded.
  LoadFailed Text
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | The report for a task that the executor could not start.
executorErrorReport :: ExecutorError -> EvalReport
executorErrorReport err =
  evalAborted ("Executor failed: " <> showText err)

-- | What an evaluation wrote to the process-global stdout and stderr handles.
data Captured =
  Captured {
    stdout :: Text,
    stderr :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

emptyCaptured :: Captured
emptyCaptured =
  Captured {stdout = "", stderr = ""}

-- | The result of the @Evaluate@ method of the gRPC service @executor@.
data EvaluationResult =
  EvaluationResult {
    captured :: Captured,
    -- | Messages the handler sent to the logger.
    logMessages :: [Text],
    -- | The reason the task couldn't be started, if any, which is also reflected in the report.
    failure :: Maybe ExecutorError,
    report :: EvalReport
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | Why the parent has no 'EvaluationResult'.
data ExecutorsError =
  -- | The evaluation failed, e.g. because the executor died.
  Unreachable Text
  |
  -- | The child's answer could not be decoded.
  Undecodable Text
  |
  -- | The evaluation isn't eligible for precompiled bytecode.
  StagedGbcFailed Text
  deriving stock (Eq, Show)

displayExecutorsError :: ExecutorsError -> Text
displayExecutorsError = \case
  Unreachable err -> "Executor unreachable: " <> err
  Undecodable err -> "Could not decode the child's result: " <> err
  StagedGbcFailed err -> "Cannot run staged bytecode: " <> err
