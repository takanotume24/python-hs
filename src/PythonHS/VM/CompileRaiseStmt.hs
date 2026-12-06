module PythonHS.VM.CompileRaiseStmt (compileRaiseStmt) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.Evaluator.Value (Value (..))
import PythonHS.VM.CompileExprResult (CompileExprResult (..))
import PythonHS.VM.CompileRaiseStmtConfig (CompileRaiseStmtConfig (..))
import PythonHS.VM.Instruction (Instruction (..))
import PythonHS.VM.IsBuiltinExceptionClass (isBuiltinExceptionClass)

-- | Compile a @raise@ statement, including the optional @from@ cause.
--
-- When a cause is present, it is evaluated first (matching CPython) and its
-- result is discarded; an error raised while evaluating the cause propagates
-- before the main exception is raised.
compileRaiseStmt :: CompileRaiseStmtConfig -> Either String CompileExprResult
compileRaiseStmt config =
  case maybeExpr of
    Nothing ->
      pure (CompileExprResult {compileExprResultCode = [RaisePendingException], compileExprResultEndIndex = baseIndex + 1})
    Just expr ->
      case expr of
        IdentifierExpr {identifierExprName = className}
          | isBuiltinExceptionClass className -> do
              (causeCode, causeNextIndex) <- compileCause baseIndex
              let mainCode = [PushConst {pushConstValue = ExceptionValue {exceptionValueClass = className, exceptionValueMessage = ""}}]
              pure
                ( CompileExprResult
                    { compileExprResultCode = causeCode ++ mainCode ++ [RaiseTop {raiseTopPos = pos}],
                      compileExprResultEndIndex = causeNextIndex + length mainCode + 1
                    }
                )
        _ -> do
          (causeCode, causeNextIndex) <- compileCause baseIndex
          exprResult <- compileExpr causeNextIndex expr
          let code = causeCode ++ compileExprResultCode exprResult ++ [RaiseTop {raiseTopPos = pos}]
          pure (CompileExprResult {compileExprResultCode = code, compileExprResultEndIndex = compileExprResultEndIndex exprResult + 1})
  where
    compileExpr = compileRaiseStmtCompileExpr config
    baseIndex = compileRaiseStmtBaseIndex config
    maybeExpr = compileRaiseStmtMaybeExpr config
    maybeCause = compileRaiseStmtCause config
    pos = compileRaiseStmtPos config

    -- \| Compile the @from@ cause, instantiating it when it is a class and
    -- discarding its value with @PopTop@. Returns the emitted code and the
    -- index after the @PopTop@.
    compileCause startIndex =
      case maybeCause of
        Just causeExpr -> do
          causeResult <- compileExpr startIndex causeExpr
          let causeCode = compileExprResultCode causeResult
          pure (causeCode ++ [InstantiateTopIfClass {instantiateTopIfClassPos = pos}, PopTop], compileExprResultEndIndex causeResult + 2)
        Nothing -> pure ([], startIndex)
