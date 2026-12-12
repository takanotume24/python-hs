module Test.Parser.ParseProgramListUnpackTargetSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram list unpack target" $ do
  it "parses [a, b] = value as an unpack assignment" $ do
    case scanTokens "[a, b] = pair\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ AssignUnpackStmt
                    { assignUnpackStmtNames = ["a", "b"],
                      assignUnpackStmtValue = IdentifierExpr {identifierExprName = "pair", identifierExprPos = Position 1 10},
                      assignUnpackStmtPos = Position 1 1
                    }
                ]
            )

  it "still parses list literal expression statements" $ do
    case scanTokens "items = [1, 2]\n[1, 2]\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens `shouldSatisfy` isRight
