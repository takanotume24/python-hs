module Test.Parser.ParseProgramDottedUnpackAssignSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram dotted unpack assign" $ do
  let parseSource source =
        case scanTokens source of
          Left scanErr -> Left (show scanErr)
          Right tokens ->
            case parseProgram tokens of
              Left parseErr -> Left (show parseErr)
              Right program -> Right program

  it "parses a tuple of dotted assignment targets" $
    parseSource "self.func, self.args, self.kwds = func, args, kwds\n" `shouldSatisfy` isRight

  it "parses dotted unpack targets with the exact AST" $
    parseSource "a.b, c = 1, 2\n"
      `shouldBe` Right
        ( Program
            [ AssignUnpackStmt
                { assignUnpackStmtNames = ["a.b", "c"],
                  assignUnpackStmtValue =
                    TupleExpr
                      { tupleExprItems =
                          [ IntegerExpr {integerExprValue = 1, integerExprPos = Position 1 10},
                            IntegerExpr {integerExprValue = 2, integerExprPos = Position 1 13}
                          ],
                        tupleExprPos = Position 1 10
                      },
                  assignUnpackStmtPos = Position 1 1
                }
            ]
        )

  it "still parses plain unpack assignment" $
    parseSource "x, y = 1, 2\n" `shouldSatisfy` isRight

  it "still parses a dotted expression statement without unpack" $
    parseSource "obj.attr\n" `shouldSatisfy` isRight

  it "still parses a single dotted assignment" $
    parseSource "self.kwds = kwds\n" `shouldSatisfy` isRight
