module PythonHS.VM.CompileSubscriptAttrAssignConfig (CompileSubscriptAttrAssignConfig (..)) where

import PythonHS.AST.Expr (Expr)
import PythonHS.Lexer.Position (Position)
import PythonHS.VM.CompileExprResult (CompileExprResult)

data CompileSubscriptAttrAssignConfig = CompileSubscriptAttrAssignConfig
  { compileSubscriptAttrAssignCompileExpr :: Int -> Expr -> Either String CompileExprResult,
    compileSubscriptAttrAssignBaseIndex :: Int,
    compileSubscriptAttrAssignTarget :: Expr,
    compileSubscriptAttrAssignAttr :: String,
    compileSubscriptAttrAssignValue :: Expr,
    compileSubscriptAttrAssignPos :: Position
  }
