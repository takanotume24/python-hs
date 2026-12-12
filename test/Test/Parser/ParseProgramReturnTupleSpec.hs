module Test.Parser.ParseProgramReturnTupleSpec (spec) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "parseProgram return with tuple" $ do
  it "parses return a, b as a tuple value" $ do
    case scanTokens "def f():\n    return 1, 2\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ FunctionDefStmt
                    { functionDefStmtName = "f",
                      functionDefStmtParams = [],
                      functionDefStmtBody =
                        [ ReturnStmt
                            { returnStmtValue =
                                TupleExpr
                                  { tupleExprItems =
                                      [ IntegerExpr {integerExprValue = 1, integerExprPos = Position 2 12},
                                        IntegerExpr {integerExprValue = 2, integerExprPos = Position 2 15}
                                      ],
                                    tupleExprPos = Position 2 12
                                  },
                              returnStmtPos = Position 2 5
                            }
                        ],
                      functionDefStmtPos = Position 1 1
                    }
                ]
            )

  it "parses return with three items" $ do
    case scanTokens "def f():\n    return 1, 2, 3\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ FunctionDefStmt
                    { functionDefStmtName = "f",
                      functionDefStmtParams = [],
                      functionDefStmtBody =
                        [ ReturnStmt
                            { returnStmtValue =
                                TupleExpr
                                  { tupleExprItems =
                                      [ IntegerExpr {integerExprValue = 1, integerExprPos = Position 2 12},
                                        IntegerExpr {integerExprValue = 2, integerExprPos = Position 2 15},
                                        IntegerExpr {integerExprValue = 3, integerExprPos = Position 2 18}
                                      ],
                                    tupleExprPos = Position 2 12
                                  },
                              returnStmtPos = Position 2 5
                            }
                        ],
                      functionDefStmtPos = Position 1 1
                    }
                ]
            )
