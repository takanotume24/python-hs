module PythonHS.Evaluator.EvalExprBinaryComparison (evalExprBinaryComparison) where

import PythonHS.AST.BinaryOperator (BinaryOperator (..))
import PythonHS.Evaluator.EvalExprBinaryComparisonConfig (EvalExprBinaryComparisonConfig (..))
import PythonHS.Evaluator.EvalExprResult (EvalExprResult (..))
import PythonHS.Evaluator.ShowPos (showPos)
import PythonHS.Evaluator.Value (Value (..))

-- | Evaluate @==@, @!=@, @<@, @>@, @<=@ and @>=@.
--
-- Integer operands are compared exactly; only mixed or non-numeric operands
-- go through Double, which loses precision beyond 2^53.
evalExprBinaryComparison :: EvalExprBinaryComparisonConfig -> Either String EvalExprResult
evalExprBinaryComparison input =
  case op of
    EqOperator -> equalityComparison (==) (==)
    NotEqOperator -> equalityComparison (/=) (/=)
    LtOperator -> orderComparison "<" (== LT)
    GtOperator -> orderComparison ">" (== GT)
    LteOperator -> orderComparison "<=" (/= GT)
    GteOperator -> orderComparison ">=" (/= LT)
    _ -> Left ("Type error: not a comparison operator at " ++ showPos pos)
  where
    evalExprFn = evalExprBinaryComparisonConfigEvalExprFn input
    env = evalExprBinaryComparisonConfigEnv input
    fenv = evalExprBinaryComparisonConfigFuncEnv input
    op = evalExprBinaryComparisonConfigOp input
    leftExpr = evalExprBinaryComparisonConfigLeftExpr input
    rightExpr = evalExprBinaryComparisonConfigRightExpr input
    pos = evalExprBinaryComparisonConfigPos input
    expectNumber = evalExprBinaryComparisonConfigExpectNumber input

    equalityComparison eqFn eqNumbersFn = do
      EvalExprResult {evalExprResultValue = leftVal, evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft} <- evalExprFn env fenv leftExpr
      EvalExprResult {evalExprResultValue = rightVal, evalExprResultOutputs = rightOuts, evalExprResultEnv = envAfterRight} <- evalExprFn envAfterLeft fenv rightExpr
      let fallback = Right (EvalExprResult {evalExprResultValue = IntValue {intValue = if eqFn leftVal rightVal then 1 else 0}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
       in case leftVal of
            IntValue {intValue = leftInt} ->
              case rightVal of
                FloatValue {floatValue = rightFloat} -> Right (EvalExprResult {evalExprResultValue = IntValue {intValue = if eqNumbersFn (fromIntegral leftInt :: Double) rightFloat then 1 else 0}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
                _ -> fallback
            FloatValue {floatValue = leftFloat} ->
              case rightVal of
                IntValue {intValue = rightInt} -> Right (EvalExprResult {evalExprResultValue = IntValue {intValue = if eqNumbersFn leftFloat (fromIntegral rightInt :: Double) then 1 else 0}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
                _ -> fallback
            _ -> fallback

    orderComparison context cmp = do
      EvalExprResult {evalExprResultValue = leftVal, evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft} <- evalExprFn env fenv leftExpr
      EvalExprResult {evalExprResultValue = rightVal, evalExprResultOutputs = rightOuts, evalExprResultEnv = envAfterRight} <- evalExprFn envAfterLeft fenv rightExpr
      case exactOrdering leftVal rightVal of
        Just ordering -> Right (EvalExprResult {evalExprResultValue = IntValue {intValue = if cmp ordering then 1 else 0}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
        Nothing -> do
          leftNumber <- expectNumber context pos leftVal
          rightNumber <- expectNumber context pos rightVal
          Right (EvalExprResult {evalExprResultValue = IntValue {intValue = if cmp (compare leftNumber rightNumber) then 1 else 0}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})

    -- \| Compare two integer operands exactly instead of rounding them
    -- through Double.
    exactOrdering IntValue {intValue = leftInt} IntValue {intValue = rightInt} = Just (compare leftInt rightInt)
    exactOrdering _ _ = Nothing
