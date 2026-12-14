module PythonHS.VM.CompileAssignTargets (compileAssignTargets) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.Evaluator.ShowPos (showPos)
import PythonHS.VM.CompileAssignTargetsConfig (CompileAssignTargetsConfig (..))
import PythonHS.VM.CompileExprResult (CompileExprResult (..))
import PythonHS.VM.CompileSubscriptAssignConfig (CompileSubscriptAssignConfig (..))
import PythonHS.VM.Instruction (Instruction (..))

-- | Compiles an unpack assignment whose targets may be names, attributes, or
-- subscripts. The right-hand side is evaluated once into temporary names, then
-- each target is stored left to right, so a swap such as
-- @values[i], values[j] = values[j], values[i]@ sees the original values.
compileAssignTargets :: CompileAssignTargetsConfig -> Either String CompileExprResult
compileAssignTargets config = do
  valueResult <- compileExpr baseIndex valueExpr
  compiledStores <- compileStores (compileExprResultEndIndex valueResult) (zip targets tempNames)
  let unpackInstruction = UnpackToNames {unpackToNamesNames = tempNames, unpackToNamesPos = pos}
      storeCode = concatMap compileExprResultCode compiledStores
      cleanupCode = fmap (\name -> DeleteName {deleteNameTarget = name}) tempNames
      code = compileExprResultCode valueResult ++ [unpackInstruction] ++ storeCode ++ cleanupCode
  pure
    CompileExprResult
      { compileExprResultCode = code,
        compileExprResultEndIndex = compileExprResultEndIndex valueResult + 1 + length storeCode + length cleanupCode
      }
  where
    compileExpr = compileAssignTargetsCompileExpr config
    compileSubscript = compileAssignTargetsCompileSubscript config
    baseIndex = compileAssignTargetsBaseIndex config
    targets = compileAssignTargetsTargets config
    valueExpr = compileAssignTargetsValue config
    pos = compileAssignTargetsPos config

    tempNames = fmap (\index -> "__python_hs_unpack_" ++ show baseIndex ++ "_" ++ show index) [0 .. length targets - 1]

    compileStores nextIndex pairs =
      case pairs of
        [] -> Right []
        (target, tempName) : rest -> do
          storeResult <- compileStore nextIndex target tempName
          restResults <- compileStores (compileExprResultEndIndex storeResult) rest
          pure (storeResult : restResults)

    compileStore nextIndex target tempName =
      case target of
        IdentifierExpr {identifierExprName = name} ->
          storeSimpleName nextIndex name tempName
        GetAttrExpr {}
          | Just name <- flattenAttrPath target ->
              storeSimpleName nextIndex name tempName
        IndexExpr {} -> storeSubscript nextIndex target tempName
        SliceExpr {} -> storeSubscript nextIndex target tempName
        _ -> Left ("VM compile error: unsupported unpack assignment target at " ++ showPos (targetPos target))

    storeSimpleName nextIndex targetName tempName = do
      loadResult <- compileExpr nextIndex (IdentifierExpr {identifierExprName = tempName, identifierExprPos = pos})
      pure
        CompileExprResult
          { compileExprResultCode = compileExprResultCode loadResult ++ [StoreName {storeNameName = targetName}],
            compileExprResultEndIndex = compileExprResultEndIndex loadResult + 1
          }

    storeSubscript nextIndex target tempName =
      compileSubscript
        CompileSubscriptAssignConfig
          { compileSubscriptAssignCompileExpr = compileExpr,
            compileSubscriptAssignBaseIndex = nextIndex,
            compileSubscriptAssignTarget = target,
            compileSubscriptAssignValue = IdentifierExpr {identifierExprName = tempName, identifierExprPos = targetPos target},
            compileSubscriptAssignPos = targetPos target
          }

    targetPos expr =
      case expr of
        IdentifierExpr {identifierExprPos = targetExprPos} -> targetExprPos
        GetAttrExpr {getAttrExprPos = targetExprPos} -> targetExprPos
        IndexExpr {indexExprPos = targetExprPos} -> targetExprPos
        SliceExpr {sliceExprPos = targetExprPos} -> targetExprPos
        _ -> pos

    flattenAttrPath expr =
      case expr of
        IdentifierExpr {identifierExprName = name} -> Just name
        GetAttrExpr {getAttrExprObj = obj, getAttrExprAttr = attr} ->
          fmap (\prefix -> prefix ++ "." ++ attr) (flattenAttrPath obj)
        _ -> Nothing
