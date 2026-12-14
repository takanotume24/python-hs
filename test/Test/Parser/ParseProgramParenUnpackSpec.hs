module Test.Parser.ParseProgramParenUnpackSpec (spec) where

import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import PythonHS.RunSourceVm (runSourceVm)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "parenthesized unpack assignment" $ do
  it "assigns a tuple to parenthesized names" $
    runSourceVm "(a, b) = (1, 2)\nprint(a)\nprint(b)\n" `shouldBe` Right ["1", "2"]

  it "assigns across multiple lines" $
    runSourceVm "(a,\n b) = (1, 2)\nprint(a + b)\n" `shouldBe` Right ["3"]

  it "supports a trailing-comma target" $
    runSourceVm "(a,) = (1,)\nprint(a)\n" `shouldBe` Right ["1"]

  it "supports dotted targets" $
    parses "class C:\n  def f(self):\n    (self.a, self.b) = (1, 2)\n" `shouldBe` True

  it "does not treat a grouped expression as an unpack target" $
    runSourceVm "(1 + 2) * 3\n" `shouldBe` Right []
  where
    parses source =
      case scanTokens source of
        Left _ -> False
        Right tokens ->
          case parseProgram tokens of
            Left _ -> False
            Right _ -> True
