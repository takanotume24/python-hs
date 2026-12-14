module Test.Parser.ParseProgramPrintCallSpec (spec) where

import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import PythonHS.RunSourceVm (runSourceVm)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "print call statements" $ do
  it "parses a keyword argument in a print call" $
    parses "print(\"a\", sep=\"-\")\n" `shouldBe` True

  it "parses mixed positional and keyword arguments" $
    parses "print(\"a\", \"b\", file=out)\n" `shouldBe` True

  it "parses an f-string with a keyword argument" $
    parses "print(f\"Class: {cls.__module__}.{cls.__qualname__}\", file=file)\n" `shouldBe` True

  it "parses keyword arguments after a call argument" $
    parses "print(open(path), file=None)\n" `shouldBe` True

  it "keeps printing a single positional argument" $
    runSourceVm "print(\"a\", file=None)\n" `shouldBe` Right ["a"]

  it "keeps printing a tuple of positional arguments" $
    runSourceVm "print(\"a\", \"b\")\n" `shouldBe` Right ["(a, b)"]
  where
    parses source =
      case scanTokens source of
        Left _ -> False
        Right tokens ->
          case parseProgram tokens of
            Left _ -> False
            Right _ -> True
