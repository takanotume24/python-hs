module Test.Parser.ParseProgramAssignChainSpec (spec) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "parseProgram chained assignment" $ do
  it "parses a = b = 5 as a chain with two targets" $ do
    case scanTokens "a = b = 5\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ AssignChainStmt
                    { assignChainStmtTargets = ["a", "b"],
                      assignChainStmtValue = IntegerExpr {integerExprValue = 5, integerExprPos = Position 1 9},
                      assignChainStmtPos = Position 1 1
                    }
                ]
            )

  it "parses a = b = c = 5 as a chain with three targets" $ do
    case scanTokens "a = b = c = 5\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ AssignChainStmt
                    { assignChainStmtTargets = ["a", "b", "c"],
                      assignChainStmtValue = IntegerExpr {integerExprValue = 5, integerExprPos = Position 1 13},
                      assignChainStmtPos = Position 1 1
                    }
                ]
            )

  it "still parses a plain assignment without chaining" $ do
    case scanTokens "a = b\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ AssignStmt
                    { assignStmtName = "a",
                      assignStmtValue = IdentifierExpr {identifierExprName = "b", identifierExprPos = Position 1 5},
                      assignStmtPos = Position 1 1
                    }
                ]
            )
