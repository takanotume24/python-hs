module Test.Parser.ParseProgramDelManySpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram del with multiple targets" $ do
  let parseProgramOrFail :: String -> Either String [Stmt]
      parseProgramOrFail source =
        case scanTokens source of
          Left err -> Left (show err)
          Right tokens ->
            case parseProgram tokens of
              Left err -> Left (show err)
              Right (Program stmts) -> Right stmts

  it "parses del with several simple targets" $
    parseProgramOrFail "del a, b\n"
      `shouldBe` Right
        [ DeleteManyStmt
            { deleteManyStmtTargets = ["a", "b"],
              deleteManyStmtPos = Position 1 1
            }
        ]

  it "parses del with several dotted targets" $
    parseProgramOrFail "del self.args, self.kwds\n"
      `shouldBe` Right
        [ DeleteManyStmt
            { deleteManyStmtTargets = ["self.args", "self.kwds"],
              deleteManyStmtPos = Position 1 1
            }
        ]

  it "still parses del with a single target" $
    parseProgramOrFail "del x\n"
      `shouldBe` Right
        [ DeleteStmt {deleteStmtTarget = "x", deleteStmtPos = Position 1 1} ]

  it "still parses del subscript" $
    parseProgramOrFail "del d['k']\n" `shouldSatisfy` isRight