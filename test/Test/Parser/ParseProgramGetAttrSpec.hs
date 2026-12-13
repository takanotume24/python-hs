module Test.Parser.ParseProgramGetAttrSpec (spec) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "parseProgram attribute access on computed values" $ do
  it "parses A().x as GetAttrExpr over a call expression" $ do
    case scanTokens "A().x\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ ExprStmt
                    { exprStmtValue =
                        GetAttrExpr
                          { getAttrExprObj = CallExpr {callExprName = "A", callExprArgs = [], callExprPos = Position 1 1},
                            getAttrExprAttr = "x",
                            getAttrExprPos = Position 1 4
                          },
                      exprStmtPos = Position 1 4
                    }
                ]
            )

  it "parses nested attribute access f().a.b as nested GetAttrExpr" $ do
    case scanTokens "f().a.b\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ ExprStmt
                    { exprStmtValue =
                        GetAttrExpr
                          { getAttrExprObj =
                              GetAttrExpr
                                { getAttrExprObj = CallExpr {callExprName = "f", callExprArgs = [], callExprPos = Position 1 1},
                                  getAttrExprAttr = "a",
                                  getAttrExprPos = Position 1 4
                                },
                            getAttrExprAttr = "b",
                            getAttrExprPos = Position 1 6
                          },
                      exprStmtPos = Position 1 6
                    }
                ]
            )

  it "still parses A().m() as a method call desugaring" $ do
    case scanTokens "A().m()\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ ExprStmt
                    { exprStmtValue =
                        CallExpr
                          { callExprName = "m",
                            callExprArgs = [CallExpr {callExprName = "A", callExprArgs = [], callExprPos = Position 1 1}],
                            callExprPos = Position 1 5
                          },
                      exprStmtPos = Position 1 5
                    }
                ]
            )

  it "still parses a.b.c as a dotted identifier" $ do
    case scanTokens "a.b.c\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ ExprStmt
                    { exprStmtValue = IdentifierExpr {identifierExprName = "a.b.c", identifierExprPos = Position 1 1},
                      exprStmtPos = Position 1 1
                    }
                ]
            )
