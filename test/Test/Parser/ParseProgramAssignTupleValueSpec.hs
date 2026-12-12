module Test.Parser.ParseProgramAssignTupleValueSpec (spec) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "parseProgram tuple assignment value" $ do
  it "parses x = 1, 2 with a tuple value" $ do
    case scanTokens "x = 1, 2\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ AssignStmt
                    { assignStmtName = "x",
                      assignStmtValue =
                        TupleExpr
                          { tupleExprItems =
                              [ IntegerExpr {integerExprValue = 1, integerExprPos = Position 1 5},
                                IntegerExpr {integerExprValue = 2, integerExprPos = Position 1 8}
                              ],
                            tupleExprPos = Position 1 5
                          },
                      assignStmtPos = Position 1 1
                    }
                ]
            )

  it "parses tuple values on the right side of unpack assignment" $ do
    case scanTokens "a, b = 1, 2\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ AssignUnpackStmt
                    { assignUnpackStmtNames = ["a", "b"],
                      assignUnpackStmtValue =
                        TupleExpr
                          { tupleExprItems =
                              [ IntegerExpr {integerExprValue = 1, integerExprPos = Position 1 8},
                                IntegerExpr {integerExprValue = 2, integerExprPos = Position 1 11}
                              ],
                            tupleExprPos = Position 1 8
                          },
                      assignUnpackStmtPos = Position 1 1
                    }
                ]
            )
