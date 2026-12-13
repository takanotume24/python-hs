module Test.Parser.ParseProgramBareYieldSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram bare yield" $ do
  it "parses a bare yield as a yield of None" $ do
    case scanTokens "def f():\n    yield\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ FunctionDefStmt
                    { functionDefStmtName = "f",
                      functionDefStmtParams = [],
                      functionDefStmtBody =
                        [ YieldStmt
                            { yieldStmtValue = NoneExpr {noneExprPos = Position 2 5},
                              yieldStmtPos = Position 2 5
                            }
                        ],
                      functionDefStmtPos = Position 1 1
                    }
                ]
            )

  it "parses yield with a value as before" $ do
    case scanTokens "def f():\n    yield x\n" of
      Left err -> fail (show err)
      Right tokens -> parseProgram tokens `shouldSatisfy` isRight
