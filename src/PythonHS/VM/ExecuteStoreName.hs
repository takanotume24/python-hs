module PythonHS.VM.ExecuteStoreName (executeStoreName) where

import PythonHS.VM.EnvState (EnvState (..))
import PythonHS.VM.ExecuteStoreNameConfig (ExecuteStoreNameConfig (..))
import PythonHS.VM.StoreNameWithAttr (storeNameWithAttr)
import PythonHS.VM.VMScopeContext (VMScopeContext (VMScopeContext))
import PythonHS.VM.VMState (VMState (..))

-- | Pops the value to store from the stack and binds it to the target
-- name, honouring top-level/global-declaration scoping rules.
executeStoreName :: ExecuteStoreNameConfig -> Either String VMState
executeStoreName config =
  case vmStack state of
    value : rest ->
      case storeNameWithAttr scopeCtx name value (envGlobals (vmEnv state)) (envLocals (vmEnv state)) of
        Left err -> Left err
        Right (newGlobals, newLocals) ->
          let newEnv = (vmEnv state) {envGlobals = newGlobals, envLocals = newLocals}
           in Right state {vmIp = vmIp state + 1, vmStack = rest, vmEnv = newEnv}
    _ -> Left "VM runtime error: store requires one value on stack"
  where
    state = executeStoreNameState config
    name = executeStoreNameName config
    scopeCtx = VMScopeContext (vmIsTopLevel state) (envGlobalDecls (vmEnv state))
