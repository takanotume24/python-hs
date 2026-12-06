module PythonHS.VM.ExecuteInstantiateTopIfClassConfig (ExecuteInstantiateTopIfClassConfig (..)) where

import PythonHS.VM.Instruction (Instruction)
import PythonHS.VM.VMState (VMState)

data ExecuteInstantiateTopIfClassConfig = ExecuteInstantiateTopIfClassConfig
  { executeInstantiateTopIfClassExecute :: VMState -> Either String VMState,
    executeInstantiateTopIfClassState :: VMState,
    executeInstantiateTopIfClassInstruction :: Instruction
  }
