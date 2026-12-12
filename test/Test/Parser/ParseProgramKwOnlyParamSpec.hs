module Test.Parser.ParseProgramKwOnlyParamSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.FunctionDefault (FunctionDefault (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram keyword-only parameters" $ do
  it "parses a bare star marker between positional and keyword-only params" $ do
    case scanTokens "def f(a, *, b=1):\n    pass\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ FunctionDefDefaultsStmt
                    { functionDefDefaultsStmtName = "f",
                      functionDefDefaultsStmtParams = ["a", "b"],
                      functionDefDefaultsStmtDefaults =
                        [ FunctionDefault
                            { functionDefaultParam = "b",
                              functionDefaultExpr = IntegerExpr {integerExprValue = 1, integerExprPos = Position 1 15}
                            }
                        ],
                      functionDefDefaultsStmtBody = [PassStmt {passStmtPos = Position 2 5}],
                      functionDefDefaultsStmtPos = Position 1 1
                    }
                ]
            )

  it "parses a leading bare star marker" $ do
    case scanTokens "def create(*, isolated=True):\n    pass\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ FunctionDefDefaultsStmt
                    { functionDefDefaultsStmtName = "create",
                      functionDefDefaultsStmtParams = ["isolated"],
                      functionDefDefaultsStmtDefaults =
                        [ FunctionDefault
                            { functionDefaultParam = "isolated",
                              functionDefaultExpr = IntegerExpr {integerExprValue = 1, integerExprPos = Position 1 24}
                            }
                        ],
                      functionDefDefaultsStmtBody = [PassStmt {passStmtPos = Position 2 5}],
                      functionDefDefaultsStmtPos = Position 1 1
                    }
                ]
            )

  it "parses keyword-only params after *args" $ do
    case scanTokens "def f(*args, b=1):\n    pass\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens `shouldSatisfy` isRight
