module PythonHS.Evaluator.EvalExprBinary (evalExprBinary) where

import PythonHS.AST.BinaryOperator (BinaryOperator (..))
import PythonHS.Evaluator.EvalExprBinaryBitwise (evalExprBinaryBitwise)
import PythonHS.Evaluator.EvalExprBinaryBitwiseConfig (EvalExprBinaryBitwiseConfig (..))
import PythonHS.Evaluator.EvalExprBinaryComparison (evalExprBinaryComparison)
import PythonHS.Evaluator.EvalExprBinaryComparisonConfig (EvalExprBinaryComparisonConfig (..))
import PythonHS.Evaluator.EvalExprBinaryIdentity (evalExprBinaryIdentity)
import PythonHS.Evaluator.EvalExprBinaryIdentityConfig (EvalExprBinaryIdentityConfig (..))
import PythonHS.Evaluator.EvalExprBinaryInput (EvalExprBinaryInput (..))
import PythonHS.Evaluator.EvalExprBinaryMembership (evalExprBinaryMembership)
import PythonHS.Evaluator.EvalExprBinaryMembershipConfig (EvalExprBinaryMembershipConfig (..))
import PythonHS.Evaluator.EvalExprBinaryPower (evalExprBinaryPower)
import PythonHS.Evaluator.EvalExprBinaryPowerConfig (EvalExprBinaryPowerConfig (..))
import PythonHS.Evaluator.EvalExprResult (EvalExprResult (..))
import PythonHS.Evaluator.ShowPos (showPos)
import PythonHS.Evaluator.Value (Value (..))
import PythonHS.Lexer.Position (Position)

evalExprBinary :: EvalExprBinaryInput -> Either String EvalExprResult
evalExprBinary input = case op of
  AddOperator -> do
    EvalExprResult {evalExprResultValue = leftVal, evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft} <- evalExprFn env fenv leftExpr
    EvalExprResult {evalExprResultValue = rightVal, evalExprResultOutputs = rightOuts, evalExprResultEnv = envAfterRight} <- evalExprFn envAfterLeft fenv rightExpr
    case leftVal of
      IntValue {intValue = leftInt} ->
        case rightVal of
          IntValue {intValue = rightInt} -> Right (EvalExprResult {evalExprResultValue = IntValue {intValue = leftInt + rightInt}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
          FloatValue {floatValue = rightFloat} -> Right (EvalExprResult {evalExprResultValue = FloatValue {floatValue = fromIntegral leftInt + rightFloat}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
          _ -> Left $ "Type error: + expects int+int or string+string at " ++ showPos pos
      FloatValue {floatValue = leftFloat} ->
        case rightVal of
          FloatValue {floatValue = rightFloat} -> Right (EvalExprResult {evalExprResultValue = FloatValue {floatValue = leftFloat + rightFloat}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
          IntValue {intValue = rightInt} -> Right (EvalExprResult {evalExprResultValue = FloatValue {floatValue = leftFloat + fromIntegral rightInt}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
          _ -> Left $ "Type error: + expects int+int or string+string at " ++ showPos pos
      StringValue {stringValue = leftString} ->
        case rightVal of
          StringValue {stringValue = rightString} -> Right (EvalExprResult {evalExprResultValue = StringValue {stringValue = leftString ++ rightString}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
          _ -> Left $ "Type error: + expects int+int or string+string at " ++ showPos pos
      _ -> Left $ "Type error: + expects int+int or string+string at " ++ showPos pos
  SubtractOperator -> evalNumericBinary env fenv leftExpr rightExpr pos SubtractOperator
  MultiplyOperator -> evalNumericBinary env fenv leftExpr rightExpr pos MultiplyOperator
  DivideOperator -> evalDivide env fenv leftExpr rightExpr pos
  FloorDivideOperator -> evalFloorDivide env fenv leftExpr rightExpr pos
  ModuloOperator -> evalModulo env fenv leftExpr rightExpr pos
  PowerOperator -> evalExprBinaryPower EvalExprBinaryPowerConfig {evalExprBinaryPowerConfigEvalExprFn = evalExprFn, evalExprBinaryPowerConfigEnv = env, evalExprBinaryPowerConfigFuncEnv = fenv, evalExprBinaryPowerConfigLeftExpr = leftExpr, evalExprBinaryPowerConfigRightExpr = rightExpr, evalExprBinaryPowerConfigPos = pos, evalExprBinaryPowerConfigExpectNumber = expectNumber "**"}
  EqOperator -> evalExprBinaryComparison EvalExprBinaryComparisonConfig {evalExprBinaryComparisonConfigEvalExprFn = evalExprFn, evalExprBinaryComparisonConfigEnv = env, evalExprBinaryComparisonConfigFuncEnv = fenv, evalExprBinaryComparisonConfigLeftExpr = leftExpr, evalExprBinaryComparisonConfigRightExpr = rightExpr, evalExprBinaryComparisonConfigOp = EqOperator, evalExprBinaryComparisonConfigPos = pos, evalExprBinaryComparisonConfigExpectNumber = expectNumber}
  NotEqOperator -> evalExprBinaryComparison EvalExprBinaryComparisonConfig {evalExprBinaryComparisonConfigEvalExprFn = evalExprFn, evalExprBinaryComparisonConfigEnv = env, evalExprBinaryComparisonConfigFuncEnv = fenv, evalExprBinaryComparisonConfigLeftExpr = leftExpr, evalExprBinaryComparisonConfigRightExpr = rightExpr, evalExprBinaryComparisonConfigOp = NotEqOperator, evalExprBinaryComparisonConfigPos = pos, evalExprBinaryComparisonConfigExpectNumber = expectNumber}
  LtOperator -> evalExprBinaryComparison EvalExprBinaryComparisonConfig {evalExprBinaryComparisonConfigEvalExprFn = evalExprFn, evalExprBinaryComparisonConfigEnv = env, evalExprBinaryComparisonConfigFuncEnv = fenv, evalExprBinaryComparisonConfigLeftExpr = leftExpr, evalExprBinaryComparisonConfigRightExpr = rightExpr, evalExprBinaryComparisonConfigOp = LtOperator, evalExprBinaryComparisonConfigPos = pos, evalExprBinaryComparisonConfigExpectNumber = expectNumber}
  GtOperator -> evalExprBinaryComparison EvalExprBinaryComparisonConfig {evalExprBinaryComparisonConfigEvalExprFn = evalExprFn, evalExprBinaryComparisonConfigEnv = env, evalExprBinaryComparisonConfigFuncEnv = fenv, evalExprBinaryComparisonConfigLeftExpr = leftExpr, evalExprBinaryComparisonConfigRightExpr = rightExpr, evalExprBinaryComparisonConfigOp = GtOperator, evalExprBinaryComparisonConfigPos = pos, evalExprBinaryComparisonConfigExpectNumber = expectNumber}
  LteOperator -> evalExprBinaryComparison EvalExprBinaryComparisonConfig {evalExprBinaryComparisonConfigEvalExprFn = evalExprFn, evalExprBinaryComparisonConfigEnv = env, evalExprBinaryComparisonConfigFuncEnv = fenv, evalExprBinaryComparisonConfigLeftExpr = leftExpr, evalExprBinaryComparisonConfigRightExpr = rightExpr, evalExprBinaryComparisonConfigOp = LteOperator, evalExprBinaryComparisonConfigPos = pos, evalExprBinaryComparisonConfigExpectNumber = expectNumber}
  GteOperator -> evalExprBinaryComparison EvalExprBinaryComparisonConfig {evalExprBinaryComparisonConfigEvalExprFn = evalExprFn, evalExprBinaryComparisonConfigEnv = env, evalExprBinaryComparisonConfigFuncEnv = fenv, evalExprBinaryComparisonConfigLeftExpr = leftExpr, evalExprBinaryComparisonConfigRightExpr = rightExpr, evalExprBinaryComparisonConfigOp = GteOperator, evalExprBinaryComparisonConfigPos = pos, evalExprBinaryComparisonConfigExpectNumber = expectNumber}
  AndOperator -> do
    EvalExprResult {evalExprResultValue = leftVal} <- evalExprFn env fenv leftExpr
    EvalExprResult {evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft} <- evalExprFn env fenv leftExpr
    leftTruthy <- expectTruthy "and" pos leftVal
    if leftTruthy == 0
      then Right (EvalExprResult {evalExprResultValue = IntValue {intValue = 0}, evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft})
      else do
        EvalExprResult {evalExprResultValue = rightVal, evalExprResultOutputs = rightOuts, evalExprResultEnv = envAfterRight} <- evalExprFn envAfterLeft fenv rightExpr
        rightTruthy <- expectTruthy "and" pos rightVal
        Right (EvalExprResult {evalExprResultValue = IntValue {intValue = if rightTruthy /= 0 then 1 else 0}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
  OrOperator -> do
    EvalExprResult {evalExprResultValue = leftVal} <- evalExprFn env fenv leftExpr
    EvalExprResult {evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft} <- evalExprFn env fenv leftExpr
    leftTruthy <- expectTruthy "or" pos leftVal
    if leftTruthy /= 0
      then Right (EvalExprResult {evalExprResultValue = IntValue {intValue = 1}, evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft})
      else do
        EvalExprResult {evalExprResultValue = rightVal, evalExprResultOutputs = rightOuts, evalExprResultEnv = envAfterRight} <- evalExprFn envAfterLeft fenv rightExpr
        rightTruthy <- expectTruthy "or" pos rightVal
        Right (EvalExprResult {evalExprResultValue = IntValue {intValue = if rightTruthy /= 0 then 1 else 0}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
  InOperator -> evalExprBinaryMembership EvalExprBinaryMembershipConfig {evalExprBinaryMembershipConfigEvalExprFn = evalExprFn, evalExprBinaryMembershipConfigEnv = env, evalExprBinaryMembershipConfigFuncEnv = fenv, evalExprBinaryMembershipConfigLeftExpr = leftExpr, evalExprBinaryMembershipConfigRightExpr = rightExpr, evalExprBinaryMembershipConfigPos = pos, evalExprBinaryMembershipConfigNegate = False}
  NotInOperator -> evalExprBinaryMembership EvalExprBinaryMembershipConfig {evalExprBinaryMembershipConfigEvalExprFn = evalExprFn, evalExprBinaryMembershipConfigEnv = env, evalExprBinaryMembershipConfigFuncEnv = fenv, evalExprBinaryMembershipConfigLeftExpr = leftExpr, evalExprBinaryMembershipConfigRightExpr = rightExpr, evalExprBinaryMembershipConfigPos = pos, evalExprBinaryMembershipConfigNegate = True}
  IsOperator -> evalExprBinaryIdentity EvalExprBinaryIdentityConfig {evalExprBinaryIdentityConfigEvalExprFn = evalExprFn, evalExprBinaryIdentityConfigEnv = env, evalExprBinaryIdentityConfigFuncEnv = fenv, evalExprBinaryIdentityConfigLeftExpr = leftExpr, evalExprBinaryIdentityConfigRightExpr = rightExpr, evalExprBinaryIdentityConfigPos = pos, evalExprBinaryIdentityConfigNegate = False}
  IsNotOperator -> evalExprBinaryIdentity EvalExprBinaryIdentityConfig {evalExprBinaryIdentityConfigEvalExprFn = evalExprFn, evalExprBinaryIdentityConfigEnv = env, evalExprBinaryIdentityConfigFuncEnv = fenv, evalExprBinaryIdentityConfigLeftExpr = leftExpr, evalExprBinaryIdentityConfigRightExpr = rightExpr, evalExprBinaryIdentityConfigPos = pos, evalExprBinaryIdentityConfigNegate = True}
  BitwiseAndOperator -> evalExprBinaryBitwise EvalExprBinaryBitwiseConfig {evalExprBinaryBitwiseConfigEvalExprFn = evalExprFn, evalExprBinaryBitwiseConfigEnv = env, evalExprBinaryBitwiseConfigFuncEnv = fenv, evalExprBinaryBitwiseConfigLeftExpr = leftExpr, evalExprBinaryBitwiseConfigRightExpr = rightExpr, evalExprBinaryBitwiseConfigOp = op, evalExprBinaryBitwiseConfigPos = pos}
  BitwiseOrOperator -> evalExprBinaryBitwise EvalExprBinaryBitwiseConfig {evalExprBinaryBitwiseConfigEvalExprFn = evalExprFn, evalExprBinaryBitwiseConfigEnv = env, evalExprBinaryBitwiseConfigFuncEnv = fenv, evalExprBinaryBitwiseConfigLeftExpr = leftExpr, evalExprBinaryBitwiseConfigRightExpr = rightExpr, evalExprBinaryBitwiseConfigOp = op, evalExprBinaryBitwiseConfigPos = pos}
  BitwiseXorOperator -> evalExprBinaryBitwise EvalExprBinaryBitwiseConfig {evalExprBinaryBitwiseConfigEvalExprFn = evalExprFn, evalExprBinaryBitwiseConfigEnv = env, evalExprBinaryBitwiseConfigFuncEnv = fenv, evalExprBinaryBitwiseConfigLeftExpr = leftExpr, evalExprBinaryBitwiseConfigRightExpr = rightExpr, evalExprBinaryBitwiseConfigOp = op, evalExprBinaryBitwiseConfigPos = pos}
  LeftShiftOperator -> evalExprBinaryBitwise EvalExprBinaryBitwiseConfig {evalExprBinaryBitwiseConfigEvalExprFn = evalExprFn, evalExprBinaryBitwiseConfigEnv = env, evalExprBinaryBitwiseConfigFuncEnv = fenv, evalExprBinaryBitwiseConfigLeftExpr = leftExpr, evalExprBinaryBitwiseConfigRightExpr = rightExpr, evalExprBinaryBitwiseConfigOp = op, evalExprBinaryBitwiseConfigPos = pos}
  RightShiftOperator -> evalExprBinaryBitwise EvalExprBinaryBitwiseConfig {evalExprBinaryBitwiseConfigEvalExprFn = evalExprFn, evalExprBinaryBitwiseConfigEnv = env, evalExprBinaryBitwiseConfigFuncEnv = fenv, evalExprBinaryBitwiseConfigLeftExpr = leftExpr, evalExprBinaryBitwiseConfigRightExpr = rightExpr, evalExprBinaryBitwiseConfigOp = op, evalExprBinaryBitwiseConfigPos = pos}
  where
    evalExprFn = evalExprBinaryEvalExprFn input
    env = evalExprBinaryEnv input
    fenv = evalExprBinaryFuncEnv input
    op = evalExprBinaryOp input
    leftExpr = evalExprBinaryLeftExpr input
    rightExpr = evalExprBinaryRightExpr input
    pos = evalExprBinaryPos input

    -- \| Numeric @-@ and @*@ that keeps integer operands exact: routing big
    -- integers through Double would silently lose precision beyond 2^53.
    evalNumericBinary currentEnv currentFenv le re pos' numericOp = do
      EvalExprResult {evalExprResultValue = leftVal, evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft} <- evalExprFn currentEnv currentFenv le
      EvalExprResult {evalExprResultValue = rightVal, evalExprResultOutputs = rightOuts, evalExprResultEnv = envAfterRight} <- evalExprFn envAfterLeft currentFenv re
      case leftVal of
        IntValue {intValue = leftInt} ->
          case rightVal of
            IntValue {intValue = rightInt} ->
              Right (EvalExprResult {evalExprResultValue = IntValue {intValue = exactNumericBinary numericOp leftInt rightInt}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
            _ -> do
              leftNumber <- expectNumber (numericOpContext numericOp) pos' leftVal
              rightNumber <- expectNumber (numericOpContext numericOp) pos' rightVal
              Right (EvalExprResult {evalExprResultValue = FloatValue {floatValue = floatNumericBinaryOp numericOp leftNumber rightNumber}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
        _ -> do
          leftNumber <- expectNumber (numericOpContext numericOp) pos' leftVal
          rightNumber <- expectNumber (numericOpContext numericOp) pos' rightVal
          Right (EvalExprResult {evalExprResultValue = FloatValue {floatValue = floatNumericBinaryOp numericOp leftNumber rightNumber}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})

    -- Only SubtractOperator and MultiplyOperator reach these helpers.
    exactNumericBinary SubtractOperator leftInt rightInt = leftInt - rightInt
    exactNumericBinary MultiplyOperator leftInt rightInt = leftInt * rightInt
    exactNumericBinary _ leftInt rightInt = leftInt - rightInt

    floatNumericBinaryOp SubtractOperator leftNumber rightNumber = leftNumber - rightNumber
    floatNumericBinaryOp MultiplyOperator leftNumber rightNumber = leftNumber * rightNumber
    floatNumericBinaryOp _ leftNumber rightNumber = leftNumber - rightNumber

    numericOpContext SubtractOperator = "-"
    numericOpContext MultiplyOperator = "*"
    numericOpContext _ = ""

    evalDivide currentEnv currentFenv le re pos' = do
      EvalExprResult {evalExprResultValue = leftVal, evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft} <- evalExprFn currentEnv currentFenv le
      EvalExprResult {evalExprResultValue = rightVal, evalExprResultOutputs = rightOuts, evalExprResultEnv = envAfterRight} <- evalExprFn envAfterLeft currentFenv re
      leftNumber <- expectNumber "/" pos' leftVal
      rightNumber <- expectNumber "/" pos' rightVal
      if rightNumber == 0
        then Left $ "Value error: division by zero at " ++ showPos pos'
        else Right (EvalExprResult {evalExprResultValue = FloatValue {floatValue = leftNumber / rightNumber}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})

    evalFloorDivide currentEnv currentFenv le re pos' = do
      EvalExprResult {evalExprResultValue = leftVal, evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft} <- evalExprFn currentEnv currentFenv le
      EvalExprResult {evalExprResultValue = rightVal, evalExprResultOutputs = rightOuts, evalExprResultEnv = envAfterRight} <- evalExprFn envAfterLeft currentFenv re
      case leftVal of
        IntValue {intValue = leftInt} ->
          case rightVal of
            IntValue {intValue = rightInt} ->
              if rightInt == 0
                then Left $ "Value error: division by zero at " ++ showPos pos'
                else Right (EvalExprResult {evalExprResultValue = IntValue {intValue = leftInt `div` rightInt}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
            _ -> floatFloorDivide pos' leftVal rightVal leftOuts rightOuts envAfterRight
        _ -> floatFloorDivide pos' leftVal rightVal leftOuts rightOuts envAfterRight

    floatFloorDivide pos' leftVal rightVal leftOuts rightOuts envAfterRight = do
      leftNumber <- expectNumber "//" pos' leftVal
      rightNumber <- expectNumber "//" pos' rightVal
      if rightNumber == 0
        then Left $ "Value error: division by zero at " ++ showPos pos'
        else
          let floored = fromIntegral (floor (leftNumber / rightNumber) :: Int)
           in Right (EvalExprResult {evalExprResultValue = FloatValue {floatValue = floored}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})

    evalModulo currentEnv currentFenv le re pos' = do
      EvalExprResult {evalExprResultValue = leftVal, evalExprResultOutputs = leftOuts, evalExprResultEnv = envAfterLeft} <- evalExprFn currentEnv currentFenv le
      EvalExprResult {evalExprResultValue = rightVal, evalExprResultOutputs = rightOuts, evalExprResultEnv = envAfterRight} <- evalExprFn envAfterLeft currentFenv re
      leftNumber <- expectNumber "%" pos' leftVal
      rightNumber <- expectNumber "%" pos' rightVal
      if rightNumber == 0
        then Left $ "Value error: modulo by zero at " ++ showPos pos'
        else
          let quotient = leftNumber / rightNumber
              floored = fromIntegral (floor quotient :: Int)
              remainder = leftNumber - rightNumber * floored
           in case leftVal of
                IntValue {intValue = leftInt} ->
                  case rightVal of
                    IntValue {intValue = rightInt} -> Right (EvalExprResult {evalExprResultValue = IntValue {intValue = leftInt `mod` rightInt}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
                    _ -> Right (EvalExprResult {evalExprResultValue = FloatValue {floatValue = remainder}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})
                _ -> Right (EvalExprResult {evalExprResultValue = FloatValue {floatValue = remainder}, evalExprResultOutputs = leftOuts ++ rightOuts, evalExprResultEnv = envAfterRight})

    expectNumber _ _ IntValue {intValue = n} = Right (fromIntegral n)
    expectNumber _ _ FloatValue {floatValue = n} = Right n
    expectNumber _ _ NoneValue = Right 0
    expectNumber context' pos' _ = Left $ "Type error: expected int in " ++ context' ++ " at " ++ showPos pos'

    expectTruthy :: String -> Position -> Value -> Either String Int
    expectTruthy _ _ IntValue {intValue = n} = Right (if n == 0 then 0 else 1)
    expectTruthy _ _ FloatValue {floatValue = n} = Right (if n == 0 then 0 else 1)
    expectTruthy _ _ NoneValue = Right 0
    expectTruthy _ _ StringValue {stringValue = s} = Right (if null s then 0 else 1)
    expectTruthy _ _ ListValue {listValueItems = vals} = Right (if null vals then 0 else 1)
    expectTruthy _ _ TupleValue {tupleValueItems = vals} = Right (if null vals then 0 else 1)
    expectTruthy _ _ DictValue {dictValuePairs = pairs} = Right (if null pairs then 0 else 1)
    expectTruthy context' pos' _ = Left $ "Type error: expected int in " ++ context' ++ " at " ++ showPos pos'
