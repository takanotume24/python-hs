module Test.Parser.RenderParseErrorWithSourceSpec (spec) where

import PythonHS.Lexer.Position (Position (..))
import PythonHS.Parser.ParseError (ParseError (..))
import PythonHS.Parser.RenderParseErrorWithSource (renderParseErrorWithSource)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "renderParseErrorWithSource" $ do
  it "appends the offending source line" $
    renderParseErrorWithSource sampleSource sampleError
      `shouldBe` "ExpectedExpression (Position {line = 2, column = 5}) at: y = (a for a in b)"

  it "omits the snippet when the line is out of range" $
    renderParseErrorWithSource sampleSource (ExpectedExpression {parseErrorPosition = Position {line = 9, column = 1}})
      `shouldBe` "ExpectedExpression (Position {line = 9, column = 1})"

  it "omits the snippet when the line is blank" $
    renderParseErrorWithSource "a = 1\n\nb = 2\n" (ExpectedExpression {parseErrorPosition = Position {line = 2, column = 1}})
      `shouldBe` "ExpectedExpression (Position {line = 2, column = 1})"

  it "handles a position before the first line" $
    renderParseErrorWithSource sampleSource (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})
      `shouldBe` "ExpectedExpression (Position {line = 0, column = 0})"
  where
    sampleSource = "x = 1\ny = (a for a in b)\n"
    sampleError = ExpectedExpression {parseErrorPosition = Position {line = 2, column = 5}}
