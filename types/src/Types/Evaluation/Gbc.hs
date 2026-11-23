-- | Messages for running precompiled bytecode in an executor.
module Types.Evaluation.Gbc where

import Data.Aeson (FromJSON, ToJSON)
import Data.Text (Text)
import GHC.Generics (Generic)
import System.OsPath.Extra (OsPath)
import Types.Api (HomeModule, ModuleName, UnitName)
import Types.Evaluation.Deps (ExtraLib)

-- | Result handling for executors, which currently can only handle a subset of @ResultSort@.
data MainType =
  -- | An action of type @IO ()@, whose result is its printed output.
  MainIO
  |
  -- | An action of type @IO String@, whose result is the returned text.
  MainString
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | The entry point of an evaluation, analogous to @main@ in a program.
-- The executor runs it after loading the modules, which by itself executes no code.
data EvaluationMain =
  EvaluationMain {
    unit :: UnitName,
    module_ :: ModuleName,
    -- | The unqualified name of the entry point.
    name :: Text,
    type_ :: MainType
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | What an executor runs for an evaluation.
data EvaluationTarget =
  EvaluationTarget {
    -- | The package databases that provide the external packages of the evaluation.
    -- The executor creates a temporary home unit with these databases for each request.
    packageDbs :: [OsPath],
    -- | Environment variables to set before running the entry point.
    env :: [(Text, Text)],
    main :: EvaluationMain
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | A home module that an evaluation needs, with the bytecode file that GHC wrote for it.
data GbcModule =
  GbcModule {
    home :: HomeModule,
    -- | Hash of the bytecode file, which identifies the version of the module.
    hash :: Text,
    -- | Directly imported home modules.
    deps :: [HomeModule],
    payload :: OsPath
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)

-- | A request to load modules and run an entry point in an executor.
--
-- The request is self-contained, so the executor decides which of its modules it has to load.
data GbcEvaluation =
  GbcEvaluation {
    target :: EvaluationTarget,
    units :: [UnitName],
    -- | The complete closure of the entry point, in dependency order.
    modules :: [GbcModule],
    -- | Native libraries to load first, skipping those that are already loaded.
    extraLibs :: [ExtraLib]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (ToJSON, FromJSON)
