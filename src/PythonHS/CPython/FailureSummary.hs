module PythonHS.CPython.FailureSummary (FailureSummary (..)) where

import PythonHS.CPython.FailureKindCount (FailureKindCount)

-- | Aggregated view of a failures file: the total number of failures, counts
-- per failure category, and counts per failure kind with a sample case.
data FailureSummary = FailureSummary
  { failureSummaryTotal :: Int,
    failureSummaryCategoryCounts :: [(String, Int)],
    failureSummaryKindCounts :: [FailureKindCount]
  }
  deriving (Eq, Show)
