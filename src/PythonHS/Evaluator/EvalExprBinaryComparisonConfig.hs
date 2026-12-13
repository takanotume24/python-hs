module PythonHS.Evaluator.EvalExprBinaryComparisonConfig (EvalExprBinaryComparisonConfig (..)) where

import PythonHS.AST.BinaryOperator (BinaryOperator)
import PythonHS.AST.Expr (Expr)
import PythonHS.Evaluator.Env (Env)
import PythonHS.Evaluator.EvalExprResult (EvalExprResult)
import PythonHS.Evaluator.FuncEnv (FuncEnv)
import PythonHS.Evaluator.Value (Value)
import PythonHS.Lexer.Position (Position)

data EvalExprBinaryComparisonConfig = EvalExprBinaryComparisonConfig
  { evalExprBinaryComparisonConfigEvalExprFn :: Env -> FuncEnv -> Expr -> Either String EvalExprResult,
    evalExprBinaryComparisonConfigEnv :: Env,
    evalExprBinaryComparisonConfigFuncEnv :: FuncEnv,
    evalExprBinaryComparisonConfigLeftExpr :: Expr,
    evalExprBinaryComparisonConfigRightExpr :: Expr,
    evalExprBinaryComparisonConfigOp :: BinaryOperator,
    evalExprBinaryComparisonConfigPos :: Position,
    evalExprBinaryComparisonConfigExpectNumber :: String -> Position -> Value -> Either String Double
  }
