module PythonHS.VM.ExecuteLoadAttr (executeLoadAttr) where

import PythonHS.Evaluator.ShowPos (showPos)
import PythonHS.VM.EnvState (EnvState (..))
import PythonHS.VM.ExecuteLoadAttrConfig (ExecuteLoadAttrConfig (..))
import PythonHS.VM.LoadAttrPath (loadAttrPath)
import PythonHS.VM.VMState (VMState (..))

-- | Pops the receiver object from the stack and pushes the resolved
-- attribute value, or fails with an attribute error.
executeLoadAttr :: ExecuteLoadAttrConfig -> Either String VMState
executeLoadAttr config =
  case vmStack state of
    objValue : restStack ->
      case loadAttrPath objValue [attrName] (envLocals (vmEnv state)) (envGlobals (vmEnv state)) of
        Nothing -> Left ("Attribute error: undefined attribute " ++ attrName ++ " at " ++ showPos attrPos)
        Just attrValue -> Right state {vmIp = vmIp state + 1, vmStack = attrValue : restStack}
    _ -> Left "VM runtime error: attribute access requires one value on stack"
  where
    state = executeLoadAttrState config
    attrName = executeLoadAttrName config
    attrPos = executeLoadAttrPos config
