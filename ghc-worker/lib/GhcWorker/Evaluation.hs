module GhcWorker.Evaluation where

import Control.Applicative ((<|>))
import Control.Monad (when)
import Data.Int (Int32)
import Data.Maybe (isNothing)
import Data.Text (pack)
import Types.Args (Args (..))
import Types.Env (Env (..))
import Types.Evaluation.Args (EvaluationArgs (..))
import Types.Log (Logger (..))
import Types.Target (TargetSpec (..))

-- | Ensure that the CLI args @--module@, @--unit@ and @--expression@ were specified.
--
-- TODO --unit is not required
validateEvaluationArgs ::
  Env ->
  IO (Either (Int32, Maybe TargetSpec) EvaluationArgs)
validateEvaluationArgs env =
  result <$> checkTarget <*> checkExpr
  where
    result (Just target) (Just expression) =
      Right EvaluationArgs {args = env.args, target, expression}
    result target _ =
      Left (1, targetFallback target)

    checkTarget = do
      when (isNothing env.args.moduleTarget) do
        env.log.fatal "worker: No module specified for evaluation"
      pure env.args.moduleTarget

    checkExpr = do
      when (isNothing env.args.expression) do
        env.log.fatal "worker: No expression specified for evaluation"
      pure (pack <$> env.args.expression)

    targetFallback modTarget =
      noTarget <|> (TargetModule <$> modTarget)

    noTarget = TargetUnknown <$> env.args.evalTargetName
