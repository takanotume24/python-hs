module Test.Parser.ParseProgramSubscriptAttrAssignSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Program (Program (..))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram subscript attribute assignment" $ do
  let parseProgramOrFail :: String -> Either String [Stmt]
      parseProgramOrFail source =
        case scanTokens source of
          Left err -> Left (show err)
          Right tokens ->
            case parseProgram tokens of
              Left err -> Left (show err)
              Right (Program stmts) -> Right stmts

  it "parses assignment to an attribute of a subscripted object" $
    parseProgramOrFail "exc_details[1].__context__ = fixed_ctx\n"
      `shouldSatisfy` isRight

  it "still parses a plain subscript assignment" $
    parseProgramOrFail "d[0] = 1\n"
      `shouldSatisfy` isRight

  it "still parses a subscripted attribute read as an expression statement" $
    parseProgramOrFail "x = obj[0].attr\n"
      `shouldSatisfy` isRight

  it "still parses a dotted attribute assignment on a simple name" $
    parseProgramOrFail "self.attr = 1\n"
      `shouldSatisfy` isRight