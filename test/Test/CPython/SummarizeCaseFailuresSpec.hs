module Test.CPython.SummarizeCaseFailuresSpec (spec) where

import PythonHS.CPython.FailureKindCount (FailureKindCount (..))
import PythonHS.CPython.FailureSummary (FailureSummary (..))
import PythonHS.CPython.SummarizeCaseFailures (summarizeCaseFailures)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "summarizeCaseFailures" $ do
  it "counts categories and kinds with one sample case each" $
    summarizeCaseFailures sampleLines
      `shouldBe` FailureSummary
        { failureSummaryTotal = 4,
          failureSummaryCategoryCounts = [("parse", 3), ("import", 1)],
          failureSummaryKindCounts =
            [ FailureKindCount
                { failureKindCountCategory = "parse",
                  failureKindCountKind = "ExpectedExpression",
                  failureKindCountCount = 3,
                  failureKindCountSampleCase = "case1"
                },
              FailureKindCount
                { failureKindCountCategory = "import",
                  failureKindCountKind = "Import error",
                  failureKindCountCount = 1,
                  failureKindCountSampleCase = "case4"
                }
            ]
        }

  it "ignores malformed lines" $
    summarizeCaseFailures ["not a failure line", sampleLines !! 0]
      `shouldBe` FailureSummary
        { failureSummaryTotal = 1,
          failureSummaryCategoryCounts = [("parse", 1)],
          failureSummaryKindCounts =
            [ FailureKindCount
                { failureKindCountCategory = "parse",
                  failureKindCountKind = "ExpectedExpression",
                  failureKindCountCount = 1,
                  failureKindCountSampleCase = "case1"
                }
            ]
        }

  it "returns an empty summary for no input" $
    summarizeCaseFailures []
      `shouldBe` FailureSummary
        { failureSummaryTotal = 0,
          failureSummaryCategoryCounts = [],
          failureSummaryKindCounts = []
        }

  it "sorts categories alphabetically when counts are equal" $
    failureSummaryCategoryCounts
      (summarizeCaseFailures ["a\tparse\tExpectedExpression (line 1, column 1)", "b\timport\tImport error: x"])
      `shouldBe` [("import", 1), ("parse", 1)]
  where
    sampleLines =
      [ "case1\tparse\tExpectedExpression (line 1, column 1)",
        "case2\tparse\tExpectedExpression (line 2, column 3)",
        "case3\tparse\tExpectedExpression (line 5, column 2)",
        "case4\timport\tImport error: No module named sample"
      ]
