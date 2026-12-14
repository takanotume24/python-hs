module PythonHS.CPython.FailureLine (FailureLine (..)) where

-- | One line of a failures file produced by @--failures-out@:
-- @caseId<TAB>category<TAB>message@.
data FailureLine = FailureLine
  { failureLineCaseId :: String,
    failureLineCategory :: String,
    failureLineMessage :: String
  }
  deriving (Eq, Show)
