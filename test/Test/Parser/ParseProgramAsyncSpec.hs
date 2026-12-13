module Test.Parser.ParseProgramAsyncSpec (spec) where

import Data.Either (isRight)
import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Program (Program (Program))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (Position))
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram async syntax" $ do
  let parseSource source =
        case scanTokens source of
          Left scanErr -> Left (show scanErr)
          Right tokens ->
            case parseProgram tokens of
              Left parseErr -> Left (show parseErr)
              Right program -> Right program

  it "parses an async def like a plain def" $
    parseSource "async def fetch():\n    pass\n" `shouldSatisfy` isRight

  it "parses async def with the exact AST" $
    parseSource "async def fetch():\n    return 1\n"
      `shouldBe` Right
        ( Program
            [ FunctionDefStmt
                { functionDefStmtName = "fetch",
                  functionDefStmtParams = [],
                  functionDefStmtBody =
                    [ ReturnStmt
                        { returnStmtValue = IntegerExpr {integerExprValue = 1, integerExprPos = Position 2 12},
                          returnStmtPos = Position 2 5
                        }
                    ],
                  functionDefStmtPos = Position 1 7
                }
            ]
        )

  it "parses async with like with" $
    parseSource "async with ctx:\n    pass\n" `shouldSatisfy` isRight

  it "parses async for like for" $
    parseSource "async for i in items:\n    pass\n" `shouldSatisfy` isRight

  it "parses await as the awaited call" $
    parseSource "x = await compute()\n" `shouldSatisfy` isRight

  it "parses await inside a return statement" $
    parseSource "async def f():\n    return await g()\n" `shouldSatisfy` isRight

  it "still parses plain code without async" $
    parseSource "async_helper = 2\n" `shouldSatisfy` isRight
