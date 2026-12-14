module PythonHS.CPython.FailureKindCount (FailureKindCount (..)) where

-- | Number of failures sharing one (category, kind) pair, plus the first
-- failing case that produced it.
data FailureKindCount = FailureKindCount
  { failureKindCountCategory :: String,
    failureKindCountKind :: String,
    failureKindCountCount :: Int,
    failureKindCountSampleCase :: String
  }
  deriving (Eq, Show)
