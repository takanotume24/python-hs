module Test.Parser.ParseProgramForTargetsSpec (spec) where

import Data.Either (isRight)
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import PythonHS.RunSourceVm (runSourceVm)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram for-loop targets" $ do
  it "parses a parenthesized tuple target" $ do
    parses "for (a, b) in pairs:\n    pass\n" `shouldSatisfy` isRight

  it "parses a bracketed tuple target" $ do
    parses "for [a, b] in pairs:\n    pass\n" `shouldSatisfy` isRight

  it "parses a bare tuple iterable" $ do
    parses "for n in 1, 2, 30:\n    pass\n" `shouldSatisfy` isRight

  it "iterates over a parenthesized tuple target" $ do
    runSourceVm "for (a, b) in [(1, 2), (3, 4)]:\n  print a\n  print b\n"
      `shouldBe` Right ["1", "2", "3", "4"]

  it "iterates over a bare tuple iterable" $ do
    runSourceVm "for n in 1, 2, 30:\n  print n\n"
      `shouldBe` Right ["1", "2", "30"]
  where
    parses source =
      case scanTokens source of
        Left err -> Left (show err)
        Right tokens ->
          case parseProgram tokens of
            Left err -> Left (show err)
            Right program -> Right program
