module Test.Parser.ParseProgramClassKeywordBaseSpec (spec) where

import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "class definition base list" $ do
  it "accepts a metaclass keyword" $
    parses "class ABC(metaclass=ABCMeta):\n  pass\n" `shouldBe` True

  it "accepts a keyword after a positional base" $
    parses "class C(A, metaclass=M):\n  pass\n" `shouldBe` True

  it "accepts a keyword before a positional base" $
    parses "class C(metaclass=M, A):\n  pass\n" `shouldBe` True

  it "accepts an unpacked base list" $
    parses "class C(*bases):\n  pass\n" `shouldBe` True

  it "accepts keyword arguments with nested parentheses" $
    parses "class C(metaclass=make_meta(Base)):\n  pass\n" `shouldBe` True

  it "accepts an empty base list" $
    parses "class C():\n  pass\n" `shouldBe` True
  where
    parses source =
      case scanTokens source of
        Left _ -> False
        Right tokens ->
          case parseProgram tokens of
            Left _ -> False
            Right _ -> True
