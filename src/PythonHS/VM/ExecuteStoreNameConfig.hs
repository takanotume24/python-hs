module PythonHS.VM.ExecuteStoreNameConfig (ExecuteStoreNameConfig (..)) where

import PythonHS.VM.VMState (VMState)

data ExecuteStoreNameConfig = ExecuteStoreNameConfig
  { executeStoreNameState :: VMState,
    executeStoreNameName :: String
  }
