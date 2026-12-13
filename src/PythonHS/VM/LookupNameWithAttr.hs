module PythonHS.VM.LookupNameWithAttr (lookupNameWithAttr) where

import Data.Map.Strict qualified as Map
import PythonHS.Evaluator.ShowPos (showPos)
import PythonHS.Evaluator.Value (Value)
import PythonHS.Lexer.Position (Position)
import PythonHS.VM.LoadAttrPath (loadAttrPath)
import PythonHS.VM.LookupName (lookupName)

lookupNameWithAttr :: String -> Position -> Map.Map String Value -> Map.Map String Value -> Either String (Maybe Value)
lookupNameWithAttr name pos localNow globalsNow =
  case break (== '.') name of
    (_, []) -> Right (lookupName name localNow globalsNow)
    (rootName, '.' : attrTail) ->
      case lookupName rootName localNow globalsNow of
        Nothing -> Right Nothing
        Just rootValue ->
          case loadAttrPath rootValue (splitAttrPath attrTail) localNow globalsNow of
            Nothing -> Left (attributeError name pos)
            Just attrValue -> Right (Just attrValue)
    _ -> Right Nothing
  where
    attributeError currentName currentPos =
      "Attribute error: undefined attribute "
        ++ currentName
        ++ " at "
        ++ showPos currentPos

    splitAttrPath path =
      case break (== '.') path of
        (segment, []) -> [segment]
        (segment, '.' : rest) -> segment : splitAttrPath rest
        _ -> [path]
