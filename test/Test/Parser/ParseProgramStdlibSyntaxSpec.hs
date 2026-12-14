module Test.Parser.ParseProgramStdlibSyntaxSpec (spec) where

import Data.Either (isRight)
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram stdlib syntax compatibility" $ do
  it "parses yield with a bare tuple" $ do
    parses "def g():\n    yield a, b\n" `shouldSatisfy` isRight

  it "parses multiple context managers in a with statement" $ do
    parses "with a() as x, b() as y:\n    pass\n" `shouldSatisfy` isRight

  it "parses match used as an attribute name" $ do
    parses "x = match.a\n" `shouldSatisfy` isRight

  it "parses a subscript with a tuple index" $ do
    parses "C[int, str]\n" `shouldSatisfy` isRight

  it "parses a dictionary comprehension" $ do
    parses "d = {i: i + 10 for i in range(10)}\n" `shouldSatisfy` isRight

  it "parses a dictionary comprehension with tuple targets" $ do
    parses "d = {key: value for key, value in items}\n" `shouldSatisfy` isRight

  it "parses a with statement with a tuple target" $ do
    parses "with cm() as (a, b):\n    pass\n" `shouldSatisfy` isRight

  it "parses match as a for-loop target" $ do
    parses "for match in (True, False):\n    pass\n" `shouldSatisfy` isRight

  it "parses case as a for-loop target" $ do
    parses "for case in items:\n    pass\n" `shouldSatisfy` isRight
  where
    parses source =
      case scanTokens source of
        Left err -> Left (show err)
        Right tokens ->
          case parseProgram tokens of
            Left err -> Left (show err)
            Right program -> Right program
