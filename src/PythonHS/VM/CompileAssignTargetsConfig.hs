module PythonHS.VM.CompileAssignTargetsConfig (CompileAssignTargetsConfig (..)) where

import PythonHS.AST.Expr (Expr)
import PythonHS.Lexer.Position (Position)
import PythonHS.VM.CompileExprResult (CompileExprResult)
import PythonHS.VM.CompileSubscriptAssignConfig (CompileSubscriptAssignConfig)

data CompileAssignTargetsConfig = CompileAssignTargetsConfig
  { compileAssignTargetsCompileExpr :: Int -> Expr -> Either String CompileExprResult,
    compileAssignTargetsCompileSubscript :: CompileSubscriptAssignConfig -> Either String CompileExprResult,
    compileAssignTargetsBaseIndex :: Int,
    compileAssignTargetsTargets :: [Expr],
    compileAssignTargetsValue :: Expr,
    compileAssignTargetsPos :: Position
  }
