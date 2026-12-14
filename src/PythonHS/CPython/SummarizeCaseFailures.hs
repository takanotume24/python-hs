module PythonHS.CPython.SummarizeCaseFailures (summarizeCaseFailures) where

import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import PythonHS.CPython.FailureKind (failureKind)
import PythonHS.CPython.FailureKindCount (FailureKindCount (..))
import PythonHS.CPython.FailureLine (FailureLine (..))
import PythonHS.CPython.FailureSummary (FailureSummary (..))
import PythonHS.CPython.ParseFailureLine (parseFailureLine)

-- | Summarize raw failures-file lines. Malformed lines are ignored; category
-- counts are sorted by descending count then name; kind counts by descending
-- count, then category, then kind. The sample case of a kind is the first
-- failing case seen for it.
summarizeCaseFailures :: [String] -> FailureSummary
summarizeCaseFailures rawLines =
  FailureSummary
    { failureSummaryTotal = length failureLines,
      failureSummaryCategoryCounts = sortCategoryCounts categoryCounts,
      failureSummaryKindCounts = sortKindCounts kindCounts
    }
  where
    failureLines = mapMaybe parseFailureLine rawLines
    categoryCounts =
      Map.toList
        ( Map.fromListWith
            (+)
            [(failureLineCategory line, 1) | line <- failureLines]
        )
    kindCounts =
      [ FailureKindCount
          { failureKindCountCategory = category,
            failureKindCountKind = kind,
            failureKindCountCount = count,
            failureKindCountSampleCase = sampleCase
          }
      | ((category, kind), (count, sampleCase)) <- Map.toList (foldl' addKind Map.empty failureLines)
      ]

    addKind counts line =
      Map.insertWith
        keepFirstSample
        (failureLineCategory line, failureKind (failureLineMessage line))
        (1 :: Int, failureLineCaseId line)
        counts

    keepFirstSample (newCount, _newSample) (oldCount, oldSample) = (oldCount + newCount, oldSample)

    sortCategoryCounts = sortOn (\(name, count) -> (negate count, name))

    sortKindCounts =
      sortOn
        ( \kindCount ->
            ( negate (failureKindCountCount kindCount),
              failureKindCountCategory kindCount,
              failureKindCountKind kindCount
            )
        )
