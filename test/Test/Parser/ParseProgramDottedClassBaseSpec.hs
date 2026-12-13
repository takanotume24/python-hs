module Test.Parser.ParseProgramDottedClassBaseSpec (spec) where

import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "parseProgram dotted class bases" $ do
  it "parses a dotted base class name" $ do
    case scanTokens "class T(unittest.TestCase):\n  pass\n" of
      Left err -> fail (show err)
      Right tokens ->
        parseProgram tokens
          `shouldBe` Right
            ( Program
                [ ClassDefStmt
                    { classDefStmtName = "T",
                      classDefStmtBase = Just "unittest.TestCase",
                      classDefStmtBody = [PassStmt {passStmtPos = Position 2 3}],
                      classDefStmtPos = Position 1 1
                    }
                ]
            )

  it "parses multiple bases keeping the first one" $
    parseProgramOrFail "class T(A, B):\n  pass\n"
      `shouldBe` Right
        [ ClassDefStmt
            { classDefStmtName = "T",
              classDefStmtBase = Just "A",
              classDefStmtBody = [PassStmt {passStmtPos = Position 2 3}],
              classDefStmtPos = Position 1 1
            }
        ]

  it "parses a multi-line base list with a trailing comma" $
    parseProgramOrFail "class T(\n    A,\n    B,\n):\n    pass\n"
      `shouldBe` Right
        [ ClassDefStmt
            { classDefStmtName = "T",
              classDefStmtBase = Just "A",
              classDefStmtBody = [PassStmt {passStmtPos = Position 5 5}],
              classDefStmtPos = Position 1 1
            }
        ]

  it "parses an empty base list" $
    parseProgramOrFail "class T():\n    pass\n"
      `shouldBe` Right
        [ ClassDefStmt
            { classDefStmtName = "T",
              classDefStmtBase = Nothing,
              classDefStmtBody = [PassStmt {passStmtPos = Position 2 5}],
              classDefStmtPos = Position 1 1
            }
        ]
  where
    parseProgramOrFail :: String -> Either String [Stmt]
    parseProgramOrFail source =
      case scanTokens source of
        Left err -> Left (show err)
        Right tokens ->
          case parseProgram tokens of
            Left err -> Left (show err)
            Right (Program stmts) -> Right stmts
