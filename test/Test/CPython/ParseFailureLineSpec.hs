module Test.CPython.ParseFailureLineSpec (spec) where

import PythonHS.CPython.FailureLine (FailureLine (..))
import PythonHS.CPython.ParseFailureLine (parseFailureLine)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "parseFailureLine" $ do
  it "parses a tab-separated failure line" $
    parseFailureLine "test_sample.py::T::test_one\tparse\tExpectedExpression (line 1, column 1)"
      `shouldBe` Just
        FailureLine
          { failureLineCaseId = "test_sample.py::T::test_one",
            failureLineCategory = "parse",
            failureLineMessage = "ExpectedExpression (line 1, column 1)"
          }

  it "keeps tabs inside the message" $
    parseFailureLine "test_sample.py::T::test_one\truntime\ttab\there"
      `shouldBe` Just
        FailureLine
          { failureLineCaseId = "test_sample.py::T::test_one",
            failureLineCategory = "runtime",
            failureLineMessage = "tab\there"
          }

  it "rejects lines with missing fields" $ do
    parseFailureLine "test_sample.py::T::test_one" `shouldBe` Nothing
    parseFailureLine "test_sample.py::T::test_one\tparse" `shouldBe` Nothing

  it "rejects an empty line" $
    parseFailureLine "" `shouldBe` Nothing
