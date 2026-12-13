module Test.Parser.ParseProgramTrailingCommaUnpackSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram trailing comma unpack" $ do
  it "parses warn, = warns as a single-name unpack assignment" $ do
    case scanTokens "warn, = warns\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ AssignUnpackStmt
                    { assignUnpackStmtNames = ["warn"],
                      assignUnpackStmtValue = IdentifierExpr {identifierExprName = "warns", identifierExprPos = Position 1 9},
                      assignUnpackStmtPos = Position 1 1
                    }
                ]
            )

  it "parses a, b, = pair as a two-name unpack assignment" $ do
    case scanTokens "a, b, = pair\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ AssignUnpackStmt
                    { assignUnpackStmtNames = ["a", "b"],
                      assignUnpackStmtValue = IdentifierExpr {identifierExprName = "pair", identifierExprPos = Position 1 9},
                      assignUnpackStmtPos = Position 1 1
                    }
                ]
            )

  it "still parses warn = warns without a trailing comma" $ do
    case scanTokens "warn = warns\n" of
      Left err -> fail (show err)
      Right tokens -> parseProgram tokens `shouldSatisfy` isRight
