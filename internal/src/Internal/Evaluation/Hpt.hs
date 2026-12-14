module Internal.Evaluation.Hpt where

import Data.Text (unpack)
import Internal.Evaluation (evaluate)
import Internal.Evaluation.Result (TupleMode (..))
import Internal.Session (withGhcMakeModule)
import Internal.State (stateHooksNoop)
import Prelude hiding (log)
import System.OsPath (OsPath)
import Types.Api (memoryUsageZero)
import Types.Args (Args (..))
import Types.BuckArgs (IsInterpreted (..))
import Types.Env (Env (..))
import Types.Evaluation.Args (EvaluationArgs (..))
import Types.Evaluation.Report (EvalReport (..), EvalStatus (..), evalAborted, evalReport)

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
    toReport <$> withGhcMakeModule stateHooksNoop Interpreted target env (const (Just <$> run homeUnit))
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
