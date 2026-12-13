module PythonHS.VM.CompileSubscriptAttrAssign (compileSubscriptAttrAssign) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.Evaluator.ShowPos (showPos)
import PythonHS.VM.CompileExprResult (CompileExprResult (..))
import PythonHS.VM.CompileSubscriptAttrAssignConfig (CompileSubscriptAttrAssignConfig (..))
import PythonHS.VM.Instruction (Instruction (..))

-- | Compiles an assignment to an attribute of a subscripted object, e.g.
-- @exc_details[1].__context__ = fixed_ctx@. The subscript root must be a
-- simple name so the updated container can be rebound afterwards.
compileSubscriptAttrAssign :: CompileSubscriptAttrAssignConfig -> Either String CompileExprResult
compileSubscriptAttrAssign config =
  case target of
    IndexExpr {indexExprBase = baseExpr, indexExprIndex = indexExpr} -> do
      rootName <- baseName baseExpr
      baseResult <- compileExpr 0 baseExpr
      indexResult <- compileExpr 0 indexExpr
      valueResult <- compileExpr 0 valueExpr
      let code =
            compileExprResultCode baseResult
              ++ compileExprResultCode indexResult
              ++ compileExprResultCode valueResult
              ++ [StoreAttrOnSubscript {storeAttrOnSubscriptAttr = attr, storeAttrOnSubscriptRootName = rootName}]
      pure
        CompileExprResult
          { compileExprResultCode = code,
            compileExprResultEndIndex = compileExprResultEndIndex valueResult + 1
          }
    _ -> Left ("VM compile error: unsupported subscript attribute assignment target at " ++ showPos pos)
  where
    compileExpr = compileSubscriptAttrAssignCompileExpr config
    target = compileSubscriptAttrAssignTarget config
    attr = compileSubscriptAttrAssignAttr config
    valueExpr = compileSubscriptAttrAssignValue config
    pos = compileSubscriptAttrAssignPos config

    baseName expr =
      case expr of
        IdentifierExpr {identifierExprName = name} -> Right name
        _ -> Left ("VM compile error: unsupported subscript attribute assignment target at " ++ showPos pos)
