module Test.CPython.WriteFailureCaseLinesSpec (spec) where

import PythonHS.CPython.CaseFailure (CaseFailure (..))
import PythonHS.CPython.CaseFailureCategory (CaseFailureCategory (AssertionFailure, ParseFailure))
import PythonHS.CPython.CaseId (CaseId (..))
import PythonHS.CPython.CaseReport (CaseReport (..))
import PythonHS.CPython.WriteFailureCaseLines (writeFailureCaseLines)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "writeFailureCaseLines" $ do
  it "writes only failing cases with category and message" $ do
    withSystemTempDirectory "write-failure-case-lines" $ \root -> do
      let failurePath = root </> "failures.txt"
      writeFailureCaseLines failurePath [passCase, parseFailCase, assertFailCase]
      contents <- readFile failurePath
      contents
        `shouldBe` unlines
          [ "test_sample.py::T::test_parse\tparse\tExpectedExpression",
            "test_sample.py::T::test_assert\tassertion\tboom"
          ]

  it "sanitizes tabs and newlines inside failure messages" $ do
    withSystemTempDirectory "write-failure-case-lines" $ \root -> do
      let failurePath = root </> "failures.txt"
      writeFailureCaseLines failurePath [multilineFailCase]
      contents <- readFile failurePath
      contents `shouldBe` "test_sample.py::T::test_multi\tassertion\tline one line two\n"

  it "appends to an existing file" $ do
    withSystemTempDirectory "write-failure-case-lines" $ \root -> do
      let failurePath = root </> "failures.txt"
      writeFailureCaseLines failurePath [assertFailCase]
      writeFailureCaseLines failurePath [parseFailCase]
      contents <- readFile failurePath
      contents
        `shouldBe` unlines
          [ "test_sample.py::T::test_assert\tassertion\tboom",
            "test_sample.py::T::test_parse\tparse\tExpectedExpression"
          ]
  where
    passCase =
      CaseReport
        { caseReportId = caseIdOf "test_ok",
          caseReportFailure = Nothing
        }

    parseFailCase =
      CaseReport
        { caseReportId = caseIdOf "test_parse",
          caseReportFailure =
            Just
              CaseFailure
                { caseFailureCategory = ParseFailure,
                  caseFailureMessage = "ExpectedExpression"
                }
        }

    assertFailCase =
      CaseReport
        { caseReportId = caseIdOf "test_assert",
          caseReportFailure =
            Just
              CaseFailure
                { caseFailureCategory = AssertionFailure,
                  caseFailureMessage = "boom"
                }
        }

    multilineFailCase =
      CaseReport
        { caseReportId = caseIdOf "test_multi",
          caseReportFailure =
            Just
              CaseFailure
                { caseFailureCategory = AssertionFailure,
                  caseFailureMessage = "line one\nline\ttwo"
                }
        }

    caseIdOf methodName =
      CaseId
        { caseIdFile = "test_sample.py",
          caseIdClassName = "T",
          caseIdMethodName = methodName
        }
