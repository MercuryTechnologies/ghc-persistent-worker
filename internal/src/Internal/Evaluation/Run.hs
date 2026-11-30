module Internal.Evaluation.Run where

import Control.Concurrent (MVar)
import Control.Monad.Catch (ExitCase (..), displayException, generalBracket)
import Control.Monad.Trans.Except (runExceptT)
import Data.Foldable (for_, traverse_)
import Data.Int (Int32)
import Data.Text (pack, unpack)
import Internal.Evaluation.Hpt (evaluateInHpt)
import Internal.Evaluation.Staged (runGbcInExecutor)
import Internal.Executors.Env (ExecutorsEnv (..))
import Internal.Executors.Lifecycle (runInExecutor)
import Prelude hiding (log)
import Types.Api (
  Event (..),
  Events (..),
  ExecutorId (..),
  RequestId,
  Target,
  targetFromModuleTarget,
  )
import Types.Args (Args (..))
import Types.Env (Env (..))
import Types.Evaluation.Args (EvaluationArgs (..))
import Types.Evaluation.Report (
  EvalReport (..),
  evalAbortMessage,
  evalAborted,
  evalExitCode,
  evalStderr,
  )
import Types.Executor.Protocol (
  EvaluationResult (..),
  ExecutorTask (..),
  ExecutorsError (..),
  displayExecutorsError,
  )
import Types.Executor.Transport (ExecutorTransport)
import Internal.Executors.Registry (ExecutorRegistry)
import Types.FeatureFlags (Feature (FeatureStagedEvaluation))
import Types.Log (Logger (..))
import Types.Settings (featureOn)
import Types.Target (TargetSpec (..))

-- | Run an action, publishing 'CompileStart' and 'CompileEnd' with evaluation metadata before and after.
withEvalEvents :: Events -> Target -> Bool -> IO EvalReport -> IO EvalReport
withEvalEvents events target process run = do
  events.publish \ requestId -> CompileStart {target, debuggable = False, process, requestId}
  fst <$> generalBracket (pure ()) (const (compileEnd . ensureReport)) (const run)
  where
    ensureReport = \case
      ExitCaseSuccess report -> report
      ExitCaseException exc -> evalAborted (pack (displayException exc))
      ExitCaseAbort -> evalAborted "unknown reason"

    compileEnd EvalReport {status, result, maxMemory} =
      events.publish \ requestId ->
        CompileEnd {
          target,
          exitCode = evalExitCode status,
          stderr = unpack (evalStderr status),
          result = result,
          maxMemory = Just maxMemory,
          noMain = False,
          requestId
        }

-- | Forward an executor's output to the logger and extract the report.
executorReport :: Logger -> Either ExecutorsError EvaluationResult -> IO EvalReport
executorReport logger = \case
  Left err ->
    pure (evalAborted (displayExecutorsError err))
  Right result -> do
    for_ result.logMessages logger.info
    pure result.report

-- | Run the evaluation in the given executor and extract its report, on behalf of the request with the given id.
--
-- Uses bytecode transfer if staged evaluation is enabled, and the executor's own session otherwise.
dispatchToExecutor ::
  Env ->
  ExecutorsEnv ->
  RequestId ->
  ExecutorId ->
  EvaluationArgs ->
  IO EvalReport
dispatchToExecutor env@Env {log, args} executorsEnv requestId executorId task =
  executorReport log =<< inExecutor
  where
    -- The settings of the request, not the worker state's, so that the choice
    -- is fixed for the whole request.
    inExecutor
      | featureOn FeatureStagedEvaluation args.settings =
          runExceptT $ runGbcInExecutor env executorsEnv executorId requestId task
      | otherwise =
          runInExecutor executorsEnv executorId requestId (EvaluateHpt task)

dispatchEvaluation ::
  Events ->
  Env ->
  MVar ExecutorRegistry ->
  ExecutorTransport ->
  RequestId ->
  EvaluationArgs ->
  IO (Int32, Maybe TargetSpec)
dispatchEvaluation events env@Env {args, log, state} executors transport requestId task = do
  report <- withEvalEvents events apiTarget process (logReport =<< run)
  pure (evalExitCode report.status, Just (TargetModule task.target))
  where
    (process, run) = case args.executor of
      Just executor ->
        (True, dispatchToExecutor env executorsEnv requestId (ExecutorId (pack executor)) task)
      Nothing ->
        (False, evaluateInHpt env task)

    logReport report = do
      traverse_ (log.info . pack) report.result
      for_ (evalAbortMessage report.status) \ message ->
        log.info ("Evaluation failed: " <> message)
      pure report

    apiTarget = targetFromModuleTarget task.target

    executorsEnv =
      ExecutorsEnv {
        worker = state,
        executors,
        publishEvent = events.publish . const,
        transport,
        logger = log
      }
