module Types.Evaluation.Hpt where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Types.Args (Args)
import Types.Target (ModuleTarget)

-- | Input data for evaluating an expression by loading dependencies into an executor's home package
-- table from cached interfaces.
data HptEvaluation =
  HptEvaluation {
    -- | Since HPT mode reuses the regular compilation machinery, it needs the full 'Args' from the
    -- main process.
    args :: Args,
    -- | The module in whose context the expression is evaluated.
    target :: ModuleTarget,
    -- | The expression to evaluate.
    expression :: String
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)
