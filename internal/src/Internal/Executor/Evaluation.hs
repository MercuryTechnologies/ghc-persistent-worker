module Internal.Executor.Evaluation where

import Control.Concurrent.MVar (MVar)
import Data.Char (isAlphaNum)
import Data.Foldable (toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text, unpack)
import Internal.Evaluation.Hpt (evaluateInHpt)
import Internal.Executor.Load (evaluateStagedGbc, evictModules)
import Internal.Executor.Output (Attach)
import Internal.Executor.Session (Executor)
import Internal.Log.Logger (loggerForLogAtLevel)
import Internal.Memory (maxMemoryUsage)
import Internal.State (readSettings)
import Types.Args (Args (..))
import Types.Env (Env (..))
import Types.Evaluation.Args (EvaluationArgs (..))
import Types.Evaluation.Report (EvalReport (..))
import Types.Executor.Protocol (
  EvaluationResult (..),
  ExecutorError (..),
  ExecutorTask (..),
  evictionResult,
  emptyCaptured,
  executorErrorReport,
  )
import Types.Log (LogConfig (..), Logger (..), TraceId, newLogWith)
import Types.Settings (Settings (..))
import Types.State (WorkerState)
import Types.Target (ModuleTarget, TargetSpec (..), renderTargetSpec)
import Types.Text (showText)

-- | Assemble the result of an evaluation, recording the executor's maximum memory usage in the report.
evaluationResult :: [Text] -> Either ExecutorError EvalReport -> IO EvaluationResult
evaluationResult logMessages result = do
  maxMemory <- maxMemoryUsage
  pure EvaluationResult {
    captured = emptyCaptured,
    logMessages,
    failure = either Just (const Nothing) result,
    report = report {maxMemory}
  }
  where
    report = either executorErrorReport id result

evaluationResultFromLogger :: Logger -> Either ExecutorError EvalReport -> IO EvaluationResult
evaluationResultFromLogger logger result = do
  logger.debug ("Evaluation result: " <> showText result)
  logMessages <- logger.flush
  evaluationResult logMessages result

-- | The result for a task that could not be run.
executorError :: ExecutorError -> IO EvaluationResult
executorError err =
  evaluationResult ["Evaluation failed: " <> showText err] (Left err)

-- | The log target for an evaluation.
-- An explicit name takes precedence, since the Buck rules specify the target name for that.
-- Otherwise, the target is the module, followed by the function name if the expression starts with one, and @:eval@.
evaluationTarget ::
  ModuleTarget ->
  String ->
  Maybe String ->
  TargetSpec
evaluationTarget moduleTarget expression = \case
  Just name ->
    TargetUnknown name
  Nothing ->
    TargetUnknown (renderTargetSpec (TargetModule moduleTarget) ++ foldMap (':' :) function ++ ":eval")
  where
    function = toList <$> nonEmpty (takeWhile (\ c -> isAlphaNum c || c == '_') expression)

-- | Create a logger for one task of the executor, honoring the log config from the settings.
-- The name prefixes the log file, and the trace id selects the build's log directory.
executorLogger :: Text -> Maybe TraceId -> MVar WorkerState -> IO Logger
executorLogger name traceId state = do
  settings <- readSettings state
  loggerForLogAtLevel settings.logConfig.level <$> newLogWith settings.logConfig (Just name) traceId

-- | Handle a task sent by the worker, preserving the executor's state across tasks.
-- The logger is the one created for this task, see 'executorLogger'.
evaluateTask ::
  Logger ->
  MVar WorkerState ->
  Executor ->
  Attach ->
  ExecutorTask a ->
  IO a
evaluateTask logger worker executorState attach = \case
  EvaluateHpt task -> do
    logger.setTarget (evaluationTarget task.target (unpack task.expression) task.args.evalTargetName)
    result <- Right <$> evaluateInHpt Env {log = logger, state = worker, args = task.args} task
    evaluationResultFromLogger logger result
  EvaluateGbc args ->
    evaluationResultFromLogger logger =<< evaluateStagedGbc executorState attach args
  EvictModules homes ->
    evictionResult <$> evictModules executorState (toList homes)

