module PythonHS.CPython.MethodBodyScanState (MethodBodyScanState (..)) where

-- | Local scan state for walking Python source lines: whether we are inside
-- the target class, the indent levels that bound class and method bodies,
-- and the accumulated body lines.
data MethodBodyScanState = MethodBodyScanState
  { methodBodyScanStateInClass :: Bool,
    methodBodyScanStateClassIndent :: Maybe Int,
    methodBodyScanStateInMethod :: Bool,
    methodBodyScanStateMethodIndent :: Maybe Int,
    methodBodyScanStateBody :: [String]
  }
