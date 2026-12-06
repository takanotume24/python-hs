module PythonHS.Evaluator.EvalForStmt (evalForStmt) where

import Data.Map.Strict qualified as Map
import PythonHS.Evaluator.DictPair (DictPair (..))
import PythonHS.Evaluator.EvalExprResult (EvalExprResult (..))
import PythonHS.Evaluator.EvalForStmtConfig (EvalForStmtConfig (..))
import PythonHS.Evaluator.EvalForStmtInput (EvalForStmtInput (..))
import PythonHS.Evaluator.EvalStmtResult (EvalStmtResult (..))
import PythonHS.Evaluator.EvalStmtRet (EvalStmtRet (..))
import PythonHS.Evaluator.ShowPos (showPos)
import PythonHS.Evaluator.Value (Value (..))
import PythonHS.Parser.ExprPos (exprPos)

-- | Evaluate a @for@ statement over an int range, list, tuple, or dict.
--
-- There is no iteration limit: the loop runs over the whole iterable.
evalForStmt :: EvalForStmtInput -> Either String EvalStmtResult
evalForStmt input = do
  iterResult <- evalExprFn env fenv iterExpr
  let iterVal = evalExprResultValue iterResult
      iterOuts = evalExprResultOutputs iterResult
      envAfterIter = evalExprResultEnv iterResult
  case iterVal of
    IntValue {intValue = maxN} ->
      let upper = max 0 maxN
       in loopRange evalStatementsFn envAfterIter fenv 0 upper ((outputs ++) . (iterOuts ++))
    ListValue {listValueItems = vals} ->
      loopList evalStatementsFn envAfterIter fenv vals ((outputs ++) . (iterOuts ++))
    TupleValue {tupleValueItems = vals} ->
      loopList evalStatementsFn envAfterIter fenv vals ((outputs ++) . (iterOuts ++))
    DictValue {dictValuePairs = pairs} ->
      loopList evalStatementsFn envAfterIter fenv (map dictPairKey pairs) ((outputs ++) . (iterOuts ++))
    _ -> Left $ "Type error: for expects iterable (int range, list, or dict) at " ++ showPos (exprPos iterExpr)
  where
    config = evalForStmtInputConfig input
    evalStatementsFn = evalForStmtEvalStatements config
    evalExprFn = evalForStmtEvalExpr config
    env = evalForStmtInputEnv input
    fenv = evalForStmtInputFuncEnv input
    outputs = evalForStmtInputOutputs input
    name = evalForStmtInputName input
    iterExpr = evalForStmtInputIterExpr input
    body = evalForStmtInputBody input
    rest = evalForStmtInputRest input

    loopRange runStatements env' fenv' idx upper outputAcc
      | idx >= upper = runStatements env' fenv' (outputAcc []) rest
      | otherwise = do
          let envWithVar = Map.insert name (IntValue idx) env'
          EvalStmtResult {evalStmtResultEnv = envAfter, evalStmtResultFuncEnv = fenvAfter, evalStmtResultOutputs = outputsAfter, evalStmtResultRet = ret} <- runStatements envWithVar fenv' [] body
          let nextOutputAcc = outputAcc . (outputsAfter ++)
          case ret of
            Just EvalStmtRet {evalStmtRetValue = BreakValue} -> runStatements envAfter fenvAfter (nextOutputAcc []) rest
            Just EvalStmtRet {evalStmtRetValue = ContinueValue} -> loopRange runStatements envAfter fenvAfter (idx + 1) upper nextOutputAcc
            Just _ ->
              Right
                EvalStmtResult
                  { evalStmtResultEnv = envAfter,
                    evalStmtResultFuncEnv = fenvAfter,
                    evalStmtResultOutputs = nextOutputAcc [],
                    evalStmtResultRet = ret
                  }
            Nothing -> loopRange runStatements envAfter fenvAfter (idx + 1) upper nextOutputAcc

    loopList runStatements env' fenv' [] outputAcc = runStatements env' fenv' (outputAcc []) rest
    loopList runStatements env' fenv' (value : remaining) outputAcc = do
      let envWithVar = Map.insert name value env'
      EvalStmtResult {evalStmtResultEnv = envAfter, evalStmtResultFuncEnv = fenvAfter, evalStmtResultOutputs = outputsAfter, evalStmtResultRet = ret} <- runStatements envWithVar fenv' [] body
      let nextOutputAcc = outputAcc . (outputsAfter ++)
      case ret of
        Just EvalStmtRet {evalStmtRetValue = BreakValue} -> runStatements envAfter fenvAfter (nextOutputAcc []) rest
        Just EvalStmtRet {evalStmtRetValue = ContinueValue} -> loopList runStatements envAfter fenvAfter remaining nextOutputAcc
        Just _ ->
          Right
            EvalStmtResult
              { evalStmtResultEnv = envAfter,
                evalStmtResultFuncEnv = fenvAfter,
                evalStmtResultOutputs = nextOutputAcc [],
                evalStmtResultRet = ret
              }
        Nothing -> loopList runStatements envAfter fenvAfter remaining nextOutputAcc
