module PythonHS.VM.ExecuteInstantiateTopIfClass (executeInstantiateTopIfClass) where

import PythonHS.Evaluator.Value (Value (ClassValue, classValueName))
import PythonHS.VM.EnvState (EnvState (..))
import PythonHS.VM.ExecuteCreateInstance (executeCreateInstance)
import PythonHS.VM.ExecuteInstantiateTopIfClassConfig (ExecuteInstantiateTopIfClassConfig (..))
import PythonHS.VM.Instruction (Instruction (InstantiateTopIfClass, instantiateTopIfClassPos))
import PythonHS.VM.VMState (VMState (..))

-- | Instantiate the value on top of the stack when it is an exception class.
--
-- This matches CPython's @do_raise@, which calls a class cause with no
-- arguments (so a failing @__init__@ propagates before the main exception is
-- raised). Non-class values (instances, @None@, other values) are left
-- untouched on the stack.
executeInstantiateTopIfClass :: ExecuteInstantiateTopIfClassConfig -> Either String VMState
executeInstantiateTopIfClass config =
  case instruction of
    InstantiateTopIfClass {instantiateTopIfClassPos = pos} ->
      case vmStack state of
        ClassValue {classValueName = className} : rest -> do
          (newStack, globalsAfter, localsAfter, functionsAfter, outputsAfter) <-
            executeCreateInstance
              execute
              (vmIsTopLevel state)
              pos
              rest
              (envLocals (vmEnv state))
              className
              []
              (envGlobals (vmEnv state))
              (envFunctions (vmEnv state))
              (vmOutputs state)
          Right
            state
              { vmIp = vmIp state + 1,
                vmStack = newStack,
                vmEnv =
                  (vmEnv state)
                    { envGlobals = globalsAfter,
                      envLocals = localsAfter,
                      envFunctions = functionsAfter
                    },
                vmOutputs = outputsAfter
              }
        _ -> Right state {vmIp = vmIp state + 1}
    _ -> Left "VM runtime error: InstantiateTopIfClass instruction mismatch"
  where
    state = executeInstantiateTopIfClassState config
    instruction = executeInstantiateTopIfClassInstruction config
    execute = executeInstantiateTopIfClassExecute config
