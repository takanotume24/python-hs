module PythonHS.VM.ExecuteLoadAttrConfig (ExecuteLoadAttrConfig (..)) where

import PythonHS.Lexer.Position (Position)
import PythonHS.VM.VMState (VMState)

data ExecuteLoadAttrConfig = ExecuteLoadAttrConfig
  { executeLoadAttrState :: VMState,
    executeLoadAttrName :: String,
    executeLoadAttrPos :: Position
  }
