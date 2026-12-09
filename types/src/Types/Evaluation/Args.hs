module Types.Evaluation.Args where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import Types.Args (Args)
import Types.Target (ModuleTarget)

-- | Input data for evaluating an expression by loading dependencies into an executor's home package
-- table from cached interfaces.
data EvaluationArgs =
  EvaluationArgs {
    -- | Since HPT mode reuses the regular compilation machinery, it needs the full 'Args' from the
    -- main process.
    args :: Args,
    -- | The module in whose context the expression is evaluated.
    target :: ModuleTarget,
    -- | The expression to evaluate.
    expression :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)
