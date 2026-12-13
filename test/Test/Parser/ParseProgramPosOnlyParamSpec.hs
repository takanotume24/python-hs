module Test.Parser.ParseProgramPosOnlyParamSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Program (Program (..))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram positional-only parameters" $ do
  let parseProgramOrFail :: String -> Either String [Stmt]
      parseProgramOrFail source =
        case scanTokens source of
          Left err -> Left (show err)
          Right tokens ->
            case parseProgram tokens of
              Left err -> Left (show err)
              Right (Program stmts) -> Right stmts

  it "parses a slash marker between positional params" $
    parseProgramOrFail "def f(a, /, b):\n    pass\n"
      `shouldBe` Right
        [ FunctionDefStmt
            { functionDefStmtName = "f",
              functionDefStmtParams = ["a", "b"],
              functionDefStmtBody = [PassStmt {passStmtPos = Position 2 5}],
              functionDefStmtPos = Position 1 1
            }
        ]

  it "parses a slash marker before *args and **kwds" $
    parseProgramOrFail "def f(callback, /, *args, **kwds):\n    pass\n"
      `shouldBe` Right
        [ FunctionDefStmt
            { functionDefStmtName = "f",
              functionDefStmtParams = ["callback", "*args", "**kwds"],
              functionDefStmtBody = [PassStmt {passStmtPos = Position 2 5}],
              functionDefStmtPos = Position 1 1
            }
        ]

  it "parses a trailing slash marker" $
    parseProgramOrFail "def f(a, b, /):\n    pass\n"
      `shouldSatisfy` isRight

  it "parses a lone slash marker with no positional params" $
    parseProgramOrFail "def f(/, *, b):\n    pass\n"
      `shouldSatisfy` isRight
