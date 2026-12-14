module Test.Parser.ParseProgramClassTrailingCommaSuiteSpec (spec) where

import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import PythonHS.RunSourceVm (runSourceVm)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "class suite with a trailing comma assignment" $ do
  it "parses a tuple-valued __slots__ before the next method" $
    parses sampleClass `shouldBe` True

  it "runs a class whose __slots__ value ends with a comma" $
    runSourceVm sampleClass `shouldBe` Right ["1"]
  where
    sampleClass =
      "class C:\n\
      \    __slots__ = 'value',\n\
      \\n\
      \    def __init__(self):\n\
      \        self.value = 1\n\
      \\n\
      \print(C().value)\n"

    parses source =
      case scanTokens source of
        Left _ -> False
        Right tokens ->
          case parseProgram tokens of
            Left _ -> False
            Right _ -> True
