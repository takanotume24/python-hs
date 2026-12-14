module Test.CPython.FailureKindSpec (spec) where

import PythonHS.CPython.FailureKind (failureKind)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "failureKind" $ do
  it "strips the position suffix of a parse error" $ do
    failureKind "ExpectedExpression (line 3, column 5)" `shouldBe` "ExpectedExpression"
    failureKind "UnexpectedCharacter 'x' (line 1, column 1)" `shouldBe` "UnexpectedCharacter 'x'"

  it "strips the detail after a colon" $
    failureKind "AssertionError: 1 != 2" `shouldBe` "AssertionError"

  it "cuts at the first separator" $
    failureKind "missing success marker, output: something" `shouldBe` "missing success marker, output"

  it "returns the whole message when there is no separator" $
    failureKind "no delimiter" `shouldBe` "no delimiter"

  it "returns the whole message when the separator is first" $
    failureKind ": leading colon" `shouldBe` ": leading colon"
