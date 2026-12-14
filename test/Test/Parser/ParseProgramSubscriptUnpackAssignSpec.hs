module Test.Parser.ParseProgramSubscriptUnpackAssignSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Program (Program (..))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram subscript unpack assignment" $ do
  let parseSource source =
        case scanTokens source of
          Left err -> Left (show err)
          Right tokens ->
            case parseProgram tokens of
              Left err -> Left (show err)
              Right (Program stmts) -> Right stmts

  it "parses a tuple of subscript targets" $
    parseSource "values[i], values[n-i-1] = values[n-i-1], values[i]\n"
      `shouldSatisfy` isRight

  it "parses a mix of a name and a subscript target" $
    parseSource "first, values[0] = 1, 2\n"
      `shouldSatisfy` isRight

  it "parses a trailing comma after the last subscript target" $
    parseSource "values[0], values[1], = 1, 2\n"
      `shouldSatisfy` isRight

  it "still parses a single subscript assignment" $
    parseSource "values[0] = 1\n"
      `shouldSatisfy` isRight

  it "still parses a subscript read as an expression statement" $
    parseSource "values[0]\n"
      `shouldSatisfy` isRight
