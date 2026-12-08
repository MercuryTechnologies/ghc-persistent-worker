module Internal.Evaluation.Result where

import Data.Functor ((<&>))
import Data.Text (Text, pack)
import GHC (GhcMonad, HscEnv, exprType)
import GHC.Builtin.Types (intTy, mkBoxedTupleTy, stringTy, unitTy)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.Type (Type)
import GHC.Driver.Env (hscInterp)
import GHC.Runtime.Interpreter (wormhole)
import GHC.Tc.Module (TcRnExprMode (..))
import GHC.Tc.Utils.TcType (tcSplitIOType_maybe)
import GHC.Types.SourceError (handleSourceError)
import GHCi.Message (EvalResult (..), EvalStatus_ (..), fromSerializableException)
import GHCi.RemoteTypes (ForeignHValue, HValueRef)
import Text.Read (readMaybe)
import Types.Evaluation.Gbc (MainType (..))
import Unsafe.Coerce (unsafeCoerce)

-- | How an execution result of @IO (Int, Int)@ is interpreted.
--
-- The Buck rules choose it: a test evaluation with @count_failures@ asks for 'TupleFailureCount'.
data TupleMode =
  -- | The pair is @(total, failed)@, and the evaluation fails if @failed /= 0@.
  TupleFailureCount
  |
  -- | No special treatment.
  TuplePlain
  deriving stock (Eq, Show)

-- | Classifies a module's @main@ result type.
-- For @IO a@, where @a@ has a 'Show' instance, the result is propagated to the events stream, for
-- clients to display or process.
data ResultSort =
  -- | Not @IO a@, @IO ()@, or @IO a@ for an @a@ without a 'Show' instance.
  ResultIgnore
  |
  -- | @main :: IO String@, propagated as is rather than shown.
  ResultString
  |
  -- | @main :: IO a@ for any other @a@ with a 'Show' instance.
  ResultShowable
  |
  -- | @main :: IO (Int, Int)@.
  -- Shown like 'ResultShowable', and additionally interpreted as @(total, failed)@ if the caller asks
  -- for it with 'TupleFailureCount'.
  --
  -- The pair is the smallest summary of a test run, the number of tests and the number of failures,
  -- as hspec's @Summary@ has them, so a test suite can report it without depending on a type from this
  -- worker. Only the Buck rules' @count_failures@ gives it a meaning; without it, the pair is shown like
  -- any other value.
  ResultCounts
  deriving stock (Eq, Show)

-- | Inspect the result type of the main function for an evaluation task.
--
-- If it has the type @IO a@, try to classify it as one of the variants of 'ResultSort'.
-- The first argument says whether @a@ has a 'Show' instance; it is only consulted for an @a@ that
-- is none of @()@, 'String' and @(Int, Int)@.
classifyResult :: Bool -> Type -> ResultSort
classifyResult showable ty =
  case tcSplitIOType_maybe ty of
    Nothing -> ResultIgnore
    Just (_ioTyCon, resTy)
      | eqType resTy unitTy -> ResultIgnore
      | eqType resTy stringTy -> ResultString
      | eqType resTy (mkBoxedTupleTy [intTy, intTy]) -> ResultCounts
      | showable -> ResultShowable
      | otherwise -> ResultIgnore

-- | Classify an expression's result in the current interactive context.
--
-- Whether the result has a 'Show' instance is decided by GHC: the expression's result is shown if
-- @Prelude.fmap Prelude.show@ applied to it type checks.
-- The context must import "Prelude" qualified, as 'resultAdapter''s statements need it too.
classifyExpression :: GhcMonad m => String -> m ResultSort
classifyExpression expression = do
  ty <- exprType TM_Inst expression
  case classifyResult False ty of
    ResultIgnore | Just (_ioTyCon, resTy) <- tcSplitIOType_maybe ty, not (eqType resTy unitTy) ->
      classifyResult <$> showable <*> pure ty
    known -> pure known
  where
    showable =
      handleSourceError (const (pure False)) do
        _ <- exprType TM_Inst ("Prelude.fmap Prelude.show (" ++ expression ++ ")")
        pure True

-- | Decide how an executor runs a binding of the given type.
-- @IO String@ returns its result as text and other @IO@ actions run for their effects.
-- Everything else is rejected, including results that would require 'Show'.
mainType :: Type -> Either Text MainType
mainType ty =
  case tcSplitIOType_maybe ty of
    Nothing -> Left "the evaluation target is not an IO action"
    Just _ ->
      case classifyResult False ty of
        ResultIgnore -> Right MainIO
        ResultString -> Right MainString
        ResultShowable -> cannotShow
        ResultCounts -> cannotShow
  where
    cannotShow = Left "the evaluation target's result is shown with its Show instance"

-- | How an expression is run and its result handled, determined once from the 'ResultSort'.
data ResultAdapter =
  ResultAdapter {
    -- | A statement that binds the expression's result to @result@.
    -- The interpreter unconditionally prints results to stdout unless they're bound.
    -- If the result is to be processed further, the bound value is a 'String'.
    statement :: String,
    -- | 'Nothing' if the result is to be ignored, otherwise decides whether the result string counts as a success.
    predicate :: Maybe (String -> Bool)
  }

-- | If the user enabled 'TupleFailureCount', parse the shown @(Int, Int)@ and treat its second element as the number of
-- failures.
countsSucceeded :: TupleMode -> String -> Bool
countsSucceeded = \case
  TupleFailureCount -> maybe False (\ (_total, failed) -> failed == 0) . readMaybe @(Int, Int)
  TuplePlain -> const True

-- | Choose the statement and the success criterion for an expression.
resultAdapter :: TupleMode -> String -> ResultSort -> ResultAdapter
resultAdapter mode expression = \case
  ResultIgnore -> ResultAdapter {statement = bound, predicate = Nothing}
  ResultString -> ResultAdapter {statement = bound, predicate = Just (const True)}
  ResultShowable -> ResultAdapter {statement = shown, predicate = Just (const True)}
  ResultCounts -> ResultAdapter {statement = shown, predicate = Just (countsSucceeded mode)}
  where
    bound = "result <- (" ++ expression ++ ")"

    shown = "result <- Prelude.fmap Prelude.show (" ++ expression ++ ")"

-- | Interpret the outcome of a statement that is expected to bind exactly one value.
--
-- Breakpoints can't occur since we neither single-step nor enable break-on-exception.
bindingResult :: EvalStatus_ [ForeignHValue] [HValueRef] -> Either Text ForeignHValue
bindingResult = \case
  EvalComplete _ (EvalSuccess [fhv]) -> Right fhv
  EvalComplete _ (EvalSuccess fhvs) ->
    Left ("Expected the statement to bind one value, but it bound " <> pack (show (length fhvs)))
  EvalComplete _ (EvalException e) -> Left (pack (show (fromSerializableException e)))
  EvalBreak {} -> Left "Evaluation stopped at an unexpected breakpoint"

checkExpressionResult ::
  HscEnv ->
  ForeignHValue ->
  Maybe (String -> Bool) ->
  IO (Bool, Maybe String)
checkExpressionResult hsc_env result = \case
  Nothing ->
    pure (True, Nothing)
  Just predicate ->
    reifyResult <&> \ value -> (predicate value, Just value)
  where
    reifyResult =
      unsafeCoerce <$> wormhole (hscInterp hsc_env) result
