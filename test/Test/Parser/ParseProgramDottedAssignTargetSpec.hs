module Test.Parser.ParseProgramDottedAssignTargetSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram dotted assignment target" $ do
  it "parses a.b = value as a dotted assignment" $ do
    case scanTokens "a.b = 5\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ AssignStmt
                    { assignStmtName = "a.b",
                      assignStmtValue = IntegerExpr {integerExprValue = 5, integerExprPos = Position 1 7},
                      assignStmtPos = Position 1 1
                    }
                ]
            )

  it "parses a.b.c = value as a dotted assignment" $ do
    case scanTokens "a.b.c = 5\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ AssignStmt
                    { assignStmtName = "a.b.c",
                      assignStmtValue = IntegerExpr {integerExprValue = 5, integerExprPos = Position 1 9},
                      assignStmtPos = Position 1 1
                    }
                ]
            )

  it "still parses dotted method calls as expression statements" $ do
    case scanTokens "a.b.c()\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens `shouldSatisfy` isRight
