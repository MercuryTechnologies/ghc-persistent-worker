module Types.Evaluation.Report where

import Data.Aeson (FromJSON, ToJSON)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import GHC.Generics (Generic)
import Types.Api (MemoryUsage, memoryUsageZero)

data EvalStatus =
  -- | A GHC exception was handled by the logger.
  EvalException
  |
  -- | The executor encountered a problem.
  EvalAborted { message :: Text }
  |
  EvalFinished { success :: Bool }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | The outcome of an eval request, produced in the worker process or in an executor, in which case it is part of
-- the 'Types.Executor.Protocol.EvaluationResult'.
data EvalReport =
  EvalReport {
    status :: EvalStatus,
    -- | The return value of the evaluated expression.
    result :: Maybe String,
    -- | Memory usage of the executor, if the evaluation ran in one.
    maxMemory :: MemoryUsage
  }
  deriving stock (Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

evalExitCode :: Num a => EvalStatus -> a
evalExitCode = \case
  EvalException -> 1
  EvalAborted _ -> 1
  EvalFinished False -> 1
  EvalFinished True -> 0

-- | The message of an aborted evaluation.
evalAbortMessage :: EvalStatus -> Maybe Text
evalAbortMessage = \case
  EvalAborted {message} -> Just message
  _ -> Nothing

evalStderr :: EvalStatus -> Text
evalStderr = fromMaybe "" . evalAbortMessage

evalReport :: EvalStatus -> EvalReport
evalReport status =
  EvalReport {status, result = Nothing, maxMemory = memoryUsageZero}

-- | The report for an evaluation that failed with an error message.
evalAborted :: Text -> EvalReport
evalAborted =
  evalReport . EvalAborted
