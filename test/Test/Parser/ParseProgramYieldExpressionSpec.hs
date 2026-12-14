module Test.Parser.ParseProgramYieldExpressionSpec (spec) where

import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import PythonHS.RunSourceVm (runSourceVm)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "yield expression" $ do
  it "parses a bare yield inside a lambda" $
    parses "generator = type((lambda: (yield))())\n" `shouldBe` True

  it "parses a bare yield inside parentheses" $
    parses "g = (yield)\n" `shouldBe` True

  it "evaluates a bare yield expression to None for now" $
    runSourceVm "x = (yield)\nprint(x)\n" `shouldBe` Right ["None"]
  where
    parses source =
      case scanTokens source of
        Left _ -> False
        Right tokens ->
          case parseProgram tokens of
            Left _ -> False
            Right _ -> True
