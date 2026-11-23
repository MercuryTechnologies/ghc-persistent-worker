-- | The wire protocol between a GHC server and an executor subprocess.
module Types.Executor.Protocol where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import Types.Api (ExecutorStatus, RequestId)
import Types.Evaluation.Args (EvaluationArgs)
import Types.Evaluation.Report (EvalReport, evalAborted)
import Types.Evaluation.Gbc (GbcEvaluation)
import Types.Text (showText)

-- | What an executor is asked to do.
data ExecutorTask =
  -- | Evaluate an expression by loading its dependencies into the executor's home package table.
  EvaluateHpt EvaluationArgs
  |
  -- | Load precompiled bytecode sent by the worker and run an entry point.
  EvaluateGbc GbcEvaluation
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | The payload of the @Evaluate@ method of the gRPC service @executor@.
data ExecutorRequest =
  ExecutorRequest {
    requestId :: RequestId,
    task :: ExecutorTask
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | The payload of the streaming @Events@ method of the gRPC service @executor@.
data ExecutorEvent =
  StatusEvent ExecutorStatus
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

-- | The result of the @Evaluate@ method of the gRPC service @executor@.
data EvaluationResult =
  EvaluationResult {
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
