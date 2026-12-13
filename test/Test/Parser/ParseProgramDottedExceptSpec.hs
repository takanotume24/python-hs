module Test.Parser.ParseProgramDottedExceptSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.ExceptSuite (ExceptSuite (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram dotted except types" $ do
  it "parses except with a dotted exception name" $ do
    case scanTokens "try:\n    pass\nexcept a.b.C:\n    pass\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ TryExceptStmt
                    { tryExceptStmtTryBody = [PassStmt {passStmtPos = Position 2 5}],
                      tryExceptStmtExceptSuites =
                        [ ExceptSuite
                            { exceptSuiteType = Just ["a.b.C"],
                              exceptSuiteAlias = Nothing,
                              exceptSuiteBody = [PassStmt {passStmtPos = Position 4 5}],
                              exceptSuitePos = Position 3 1
                            }
                        ],
                      tryExceptStmtElseBody = Nothing,
                      tryExceptStmtFinallyBody = Nothing,
                      tryExceptStmtPos = Position 1 1
                    }
                ]
            )

  it "parses except with dotted names in parentheses" $ do
    case scanTokens "try:\n    pass\nexcept (a.b.C, d.e.F) as err:\n    pass\n" of
      Left err -> fail (show err)
      Right tokens -> parseProgram tokens `shouldSatisfy` isRight
