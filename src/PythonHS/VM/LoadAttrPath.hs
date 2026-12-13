module PythonHS.VM.LoadAttrPath (loadAttrPath) where

import Data.Map.Strict qualified as Map
import PythonHS.Evaluator.ModuleAttr (ModuleAttr (..))
import PythonHS.Evaluator.Value (Value (ClassValue, FunctionRefValue, InstanceValue, ModuleValue, NoneValue))
import PythonHS.VM.IsBuiltinCallableName (isBuiltinCallableName)
import PythonHS.VM.LookupName (lookupName)
import PythonHS.VM.MethodContextBindings (methodContextBindings)
import PythonHS.VM.MethodKind (MethodKind (..))
import PythonHS.VM.MethodNamePair (MethodNamePair (..))
import PythonHS.VM.ModulePrefixFor (modulePrefixFor)

-- | Resolves an attribute path against a value, supporting instances
-- (including class attributes and bound methods), classes, and modules.
-- Returns Nothing when any segment of the path cannot be resolved.
loadAttrPath :: Value -> [String] -> Map.Map String Value -> Map.Map String Value -> Maybe Value
loadAttrPath currentValue attrs localNow globalsNow =
  case attrs of
    [] -> Just currentValue
    attrName : restAttrs ->
      case currentValue of
        InstanceValue className attrPairs ->
          case lookup attrName attrPairs of
            Just attrValue -> loadAttrPath attrValue restAttrs localNow globalsNow
            Nothing ->
              case findClassAttrOrMethod className attrName of
                Just (Right attrValue) -> loadAttrPath attrValue restAttrs localNow globalsNow
                Just (Left methodPair) -> loadAttrPath (methodRefForInstance methodPair currentValue className) restAttrs localNow globalsNow
                Nothing
                  | isBuiltinCallableName attrName ->
                      loadAttrPath
                        (FunctionRefValue attrName [("__python_hs_bound_self__", currentValue)])
                        restAttrs
                        localNow
                        globalsNow
                  | otherwise -> Nothing
        ClassValue className _ _ _ ->
          case findClassAttrOrMethod className attrName of
            Just (Right attrValue) -> loadAttrPath attrValue restAttrs localNow globalsNow
            Just (Left methodPair) -> loadAttrPath (methodRefForClass methodPair currentValue className) restAttrs localNow globalsNow
            Nothing -> Nothing
        ModuleValue moduleName moduleAttrs ->
          case filter (\attr -> moduleAttrName attr == attrName) moduleAttrs of
            (attr : _) -> loadAttrPath (moduleAttrValue attr) restAttrs localNow globalsNow
            [] ->
              let mappedName = modulePrefixFor (splitAttrPath moduleName) ++ attrName
               in case lookupName mappedName localNow globalsNow of
                    Just attrValue -> loadAttrPath attrValue restAttrs localNow globalsNow
                    Nothing -> Nothing
        _ -> Nothing
  where
    splitAttrPath path =
      case break (== '.') path of
        (segment, []) -> [segment]
        (segment, '.' : rest) -> segment : splitAttrPath rest
        _ -> [path]

    findClassAttrOrMethod className attrName =
      case lookupName className localNow globalsNow of
        Just (ClassValue _ maybeBase methods classAttrs) ->
          case lookup attrName classAttrs of
            Just attrValue -> Just (Right attrValue)
            Nothing ->
              case filter (\methodPair -> methodNamePairOriginal methodPair == attrName) methods of
                (methodPair : _) -> Just (Left methodPair)
                [] ->
                  case maybeBase of
                    Just baseName -> findClassAttrOrMethod baseName attrName
                    Nothing -> Nothing
        _ -> Nothing

    methodRefForInstance methodPair instanceValue className =
      case methodNamePairKind methodPair of
        StaticMethod -> FunctionRefValue (methodNamePairMangled methodPair) (methodContextBindings className NoneValue)
        ClassMethod ->
          case lookupName className localNow globalsNow of
            Just classValue@ClassValue {} -> FunctionRefValue (methodNamePairMangled methodPair) (methodContextBindings className classValue ++ [("__python_hs_bound_self__", classValue)])
            _ -> FunctionRefValue (methodNamePairMangled methodPair) (methodContextBindings className NoneValue)
        InstanceMethod -> FunctionRefValue (methodNamePairMangled methodPair) (methodContextBindings className instanceValue ++ [("__python_hs_bound_self__", instanceValue)])

    methodRefForClass methodPair classValue className =
      case methodNamePairKind methodPair of
        StaticMethod -> FunctionRefValue (methodNamePairMangled methodPair) (methodContextBindings className NoneValue)
        ClassMethod -> FunctionRefValue (methodNamePairMangled methodPair) (methodContextBindings className classValue ++ [("__python_hs_bound_self__", classValue)])
        InstanceMethod -> FunctionRefValue (methodNamePairMangled methodPair) (methodContextBindings className NoneValue)
