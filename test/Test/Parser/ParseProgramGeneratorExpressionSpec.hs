module Test.Parser.ParseProgramGeneratorExpressionSpec (spec) where

import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import PythonHS.RunSourceVm (runSourceVm)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "generator expression" $ do
  it "parses a generator expression as a call argument" $
    parses "result = any(x > 1 for x in items)\n" `shouldBe` True

  it "parses a generator expression in parentheses" $
    parses "g = (x for x in items)\n" `shouldBe` True

  it "evaluates a generator expression passed to any" $
    runSourceVm "items = [1, 2]\nprint(any(x > 1 for x in items))\n" `shouldBe` Right ["1"]

  it "evaluates a generator expression passed to all" $
    runSourceVm "items = [2, 3]\nprint(all(x > 1 for x in items))\n" `shouldBe` Right ["1"]
  where
    parses source =
      case scanTokens source of
        Left _ -> False
        Right tokens ->
          case parseProgram tokens of
            Left _ -> False
            Right _ -> True
