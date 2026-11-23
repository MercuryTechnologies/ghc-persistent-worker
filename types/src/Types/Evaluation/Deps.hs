-- | Types describing the bytecode an executor needs for an evaluation.
module Types.Evaluation.Deps where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Fingerprint (Fingerprint)
import GHC.Generics (Generic)
import GHC.Unit.Types (HomeUnitModule)
import System.OsPath.Extra (OsPath)

-- | A home module needed by an evaluation, with its bytecode file.
data EvaluationDep =
  EvaluationDep {
    home :: HomeUnitModule,
    -- | Hash of the bytecode file, used to detect changes of the module.
    hash :: Fingerprint,
    -- | Directly imported home modules.
    deps :: [HomeUnitModule],
    -- | The bytecode file written by GHC for the module.
    bytecode :: OsPath
  }
  deriving stock (Eq)

-- | A native library that the executor loads before the bytecode that needs it.
data ExtraLib =
  ExtraLib {
    -- | Search directories.
    paths :: [OsPath],
    -- | Library name as passed to the linker with @-l@, without prefix and extension.
    name :: Text
  }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)
