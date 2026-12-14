module Test.Parser.ParseProgramEllipsisSpec (spec) where

import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import PythonHS.RunSourceVm (runSourceVm)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "ellipsis literal" $ do
  it "parses an ellipsis on the right-hand side" $
    parses "x = ...\n" `shouldBe` True

  it "parses an ellipsis inside a call" $
    parses "EllipsisType = type(...)\n" `shouldBe` True

  it "evaluates an ellipsis to None for now" $
    runSourceVm "x = ...\nprint(x)\n" `shouldBe` Right ["None"]

  it "evaluates type(...) without a name error" $
    runSourceVm "print(type(...))\n" `shouldBe` Right ["NoneType"]
  where
    parses source =
      case scanTokens source of
        Left _ -> False
        Right tokens ->
          case parseProgram tokens of
            Left _ -> False
            Right _ -> True
