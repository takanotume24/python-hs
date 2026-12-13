module Test.Parser.ParseProgramKeywordAttributeSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram keyword attribute names" $ do
  let parseSource source =
        case scanTokens source of
          Left scanErr -> Left (show scanErr)
          Right tokens ->
            case parseProgram tokens of
              Left parseErr -> Left (show parseErr)
              Right program -> Right program

  it "parses a method call on a keyword-named attribute" $
    parseSource "x = re.match('a', 'a')\n" `shouldSatisfy` isRight

  it "parses attribute access with a keyword name in a condition" $
    parseSource "if rerun.match:\n    pass\n" `shouldSatisfy` isRight

  it "parses assignment to a keyword-named attribute" $
    parseSource "self.case = 'empty set'\n" `shouldSatisfy` isRight

  it "parses chained keyword attributes" $
    parseSource "y = a.match.case\n" `shouldSatisfy` isRight

  it "parses a plain keyword attribute value with the exact AST" $
    parseSource "y = obj.case\n"
      `shouldBe` Right
        ( Program
            [ AssignStmt
                { assignStmtName = "y",
                  assignStmtValue = IdentifierExpr {identifierExprName = "obj.case", identifierExprPos = Position 1 5},
                  assignStmtPos = Position 1 1
                }
            ]
        )

  it "still parses plain attribute access" $
    parseSource "x = obj.attr\n" `shouldSatisfy` isRight
