module PythonHS.Parser.ConcatenateStrings (concatenateStrings) where

import PythonHS.AST.BinaryOperator (BinaryOperator (AddOperator))
import PythonHS.AST.Expr (Expr (..))
import PythonHS.Parser.ExprPos (exprPos)

-- | Join two adjacent string expressions with @+@, matching Python's implicit
-- string literal concatenation (e.g. @f"a" f"b"@).
concatenateStrings :: Expr -> Expr -> Expr
concatenateStrings leftExpr rightExpr =
  BinaryExpr
    { binaryExprOp = AddOperator,
      binaryExprLeft = leftExpr,
      binaryExprRight = rightExpr,
      binaryExprPos = exprPos leftExpr
    }
