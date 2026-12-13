module PythonHS.VM.ExecuteStoreAttrOnSubscript (executeStoreAttrOnSubscript) where

import PythonHS.Evaluator.Value (Value (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.VM.EnvState (EnvState (..))
import PythonHS.VM.GetitemValue (getitemValue)
import PythonHS.VM.GetitemValueConfig (GetitemValueConfig (..))
import PythonHS.VM.SetitemValue (setitemValue)
import PythonHS.VM.SetitemValueConfig (SetitemValueConfig (..))
import PythonHS.VM.StoreNameWithAttr (storeNameWithAttr)
import PythonHS.VM.VMScopeContext (VMScopeContext (..))
import PythonHS.VM.VMState (VMState (..))

-- | Executes @StoreAttrOnSubscript@: pops a value, an index and a container
-- from the stack, updates one attribute of the object selected by the index,
-- writes the updated object back into the container, and rebinds the
-- container's root name. Mirrors the copy-then-rebind semantics used by
-- @__python_hs_setitem__@ subscript assignment.
executeStoreAttrOnSubscript :: VMState -> String -> String -> Either String VMState
executeStoreAttrOnSubscript state attrName rootName =
  case vmStack state of
    value : index : container : rest -> do
      objectValue <- getitemValue GetitemValueConfig {getitemValuePos = fallbackPos, getitemValueSeqValue = container, getitemValueIndexValue = index}
      newObject <- storeAttrOnObject objectValue attrName value
      newContainer <- setitemValue SetitemValueConfig {setitemValuePos = fallbackPos, setitemValueSeqValue = container, setitemValueIndexValue = index, setitemValueNewValue = newObject}
      let scopeCtx = VMScopeContext {vmScopeContextIsTopLevel = vmIsTopLevel state, vmScopeContextGlobalDecls = envGlobalDecls (vmEnv state)}
          envNow = vmEnv state
      (newGlobals, newLocals) <- storeNameWithAttr scopeCtx rootName newContainer (envGlobals envNow) (envLocals envNow)
      Right
        state
          { vmIp = vmIp state + 1,
            vmStack = rest,
            vmEnv = (envNow) {envGlobals = newGlobals, envLocals = newLocals}
          }
    _ -> Left "VM runtime error: store attribute on subscript requires three values on stack"
  where
    fallbackPos = Position 0 0

    -- Attribute update on the selected object, honouring frozen dataclass
    -- instances like StoreNameWithAttr does for plain attribute stores.
    storeAttrOnObject currentValue targetAttrName valueToStore =
      case currentValue of
        InstanceValue className attrPairs ->
          if isFrozenInstance attrPairs && targetAttrName /= "__python_hs_frozen__"
            then Left ("Type error: cannot assign to frozen dataclass field " ++ targetAttrName ++ " at 0:0")
            else Right (InstanceValue className (upsertAttr targetAttrName valueToStore attrPairs))
        ClassValue className maybeBase methods classAttrs ->
          Right (ClassValue className maybeBase methods (upsertAttr targetAttrName valueToStore classAttrs))
        _ -> Left "Type error: attribute assignment expects instance or class at 0:0"

    isFrozenInstance attrPairs =
      case lookup "__python_hs_frozen__" attrPairs of
        Just (IntValue n) -> n /= 0
        _ -> False

    upsertAttr key newValue pairs =
      case pairs of
        [] -> [(key, newValue)]
        (pairKey, pairValue) : restPairs ->
          if pairKey == key
            then (key, newValue) : restPairs
            else (pairKey, pairValue) : upsertAttr key newValue restPairs
