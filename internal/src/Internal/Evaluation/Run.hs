module Internal.Evaluation.Run where

import Control.Concurrent (MVar)
import Control.Monad.Catch (ExitCase (..), displayException, generalBracket)
import Data.Foldable (for_, traverse_)
import Data.Int (Int32)
import Data.Text (pack, unpack)
import Internal.Evaluation (evaluate)
import Internal.Evaluation.Result (TupleMode (..))
import Internal.Executors.Env (ExecutorsEnv (..))
import Internal.Executors.Lifecycle (runInExecutor)
import Internal.Session (withGhcMakeModule)
import Prelude hiding (log)
import System.OsPath (OsPath)
import Types.Api (Event (..), Events (..), ExecutorId (..), RequestId, Target, memoryUsageZero, targetFromModuleTarget)
import Types.Args (Args (..))
import Types.BuckArgs (IsInterpreted (..))
import Types.Env (Env (..))
import Types.Evaluation.Args (EvaluationArgs (..))
import Types.Evaluation.Report (
  EvalReport (..),
  EvalStatus (..),
  evalAbortMessage,
  evalAborted,
  evalExitCode,
  evalReport,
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

-- | Run the continuation with the home unit path from the CLI args, or abort the evaluation if @--home-unit@ was not
-- specified.
withHomeUnit :: Args -> (OsPath -> IO EvalReport) -> IO EvalReport
withHomeUnit args use =
  maybe (pure (evalAborted "No home unit configured for execute target")) use args.homeUnit

-- | Evaluate the expression in a session for the module target, using the arguments in the 'Env'.
-- This is used both in the worker's main process and in executors.
evaluateInHpt :: Env -> EvaluationArgs -> IO EvalReport
evaluateInHpt env EvaluationArgs {target, expression} =
  withHomeUnit env.args \ homeUnit ->
    toReport <$> withGhcMakeModule Interpreted target env (const (Just <$> run homeUnit))
  where
    toReport = \case
      Nothing ->
        evalReport EvalException
      Just (Left message) ->
        evalAborted message
      Just (Right (success, result)) ->
        EvalReport {status = EvalFinished {success}, result, maxMemory = memoryUsageZero}

    run homeUnit = evaluate env homeUnit target mode (unpack expression)

    mode = if env.args.evalCountFailures then TupleFailureCount else TuplePlain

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
