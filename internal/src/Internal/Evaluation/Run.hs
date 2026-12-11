module Internal.Evaluation.Run where

import Control.Concurrent (MVar)
import Control.Monad.Catch (ExitCase (..), displayException, generalBracket)
import Data.Foldable (for_, traverse_)
import Data.Int (Int32)
import Data.Text (pack, unpack)
import Internal.Evaluation.Hpt (evaluateInHpt)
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
  ExecutorsError,
  displayExecutorsError,
  )
import Types.Executor.Transport (ExecutorTransport)
import Internal.Executors.Registry (ExecutorRegistry)
import Types.Log (Logger (..))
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

evaluateModule ::
  Events ->
  Env ->
  MVar ExecutorRegistry ->
  ExecutorTransport ->
  RequestId ->
  EvaluationArgs ->
  IO (Int32, Maybe TargetSpec)
evaluateModule events env@Env {args, log, state} executors transport requestId task = do
  report <- withEvalEvents events apiTarget process (run >>= logReport)
  pure (evalExitCode report.status, Just (TargetModule task.target))
  where
    (process, run) = case args.executor of
      Just executor -> (True, inExecutor (ExecutorId (pack executor)))
      Nothing -> (False, evaluateInHpt env task)

    inExecutor executorId =
      executorReport log =<< runInExecutor executorsEnv executorId requestId (EvaluateHpt task)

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
