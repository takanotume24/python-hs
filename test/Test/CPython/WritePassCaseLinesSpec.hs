module Test.CPython.WritePassCaseLinesSpec (spec) where

import PythonHS.CPython.CaseFailure (CaseFailure (..))
import PythonHS.CPython.CaseFailureCategory (CaseFailureCategory (AssertionFailure))
import PythonHS.CPython.CaseId (CaseId (..))
import PythonHS.CPython.CaseReport (CaseReport (..))
import PythonHS.CPython.WritePassCaseLines (writePassCaseLines)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "writePassCaseLines" $ do
  it "writes only passing cases in allowlist form" $ do
    withSystemTempDirectory "write-pass-case-lines" $ \root -> do
      let passPath = root </> "pass.txt"
      writePassCaseLines passPath [passCase, failCase]
      contents <- readFile passPath
      contents `shouldBe` "test_sample.py::T::test_ok\n"

  it "appends to an existing file" $ do
    withSystemTempDirectory "write-pass-case-lines" $ \root -> do
      let passPath = root </> "pass.txt"
      writePassCaseLines passPath [passCase]
      writePassCaseLines passPath [passCase, failCase]
      contents <- readFile passPath
      contents
        `shouldBe` unlines
          [ "test_sample.py::T::test_ok",
            "test_sample.py::T::test_ok"
          ]
  where
    passCase =
      CaseReport
        { caseReportId = caseIdOf "test_ok",
          caseReportFailure = Nothing
        }

    failCase =
      CaseReport
        { caseReportId = caseIdOf "test_bad",
          caseReportFailure =
            Just
              CaseFailure
                { caseFailureCategory = AssertionFailure,
                  caseFailureMessage = "boom"
                }
        }

    caseIdOf methodName =
      CaseId
        { caseIdFile = "test_sample.py",
          caseIdClassName = "T",
          caseIdMethodName = methodName
        }
