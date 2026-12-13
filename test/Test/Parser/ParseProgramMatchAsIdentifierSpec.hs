module Test.Parser.ParseProgramMatchAsIdentifierSpec (spec) where

import Data.Either (isRight)
import PythonHS.Lexer.ScanTokens (scanTokens)
import PythonHS.Parser.ParseProgram (parseProgram)
import Test.Hspec (Spec, describe, it, shouldSatisfy)

spec :: Spec
spec = describe "parseProgram match used as an identifier" $ do
  let parseSource source =
        case scanTokens source of
          Left scanErr -> Left (show scanErr)
          Right tokens ->
            case parseProgram tokens of
              Left parseErr -> Left (show parseErr)
              Right program -> Right program

  it "parses match as the first unpack target" $
    parseSource "match, rest = excinst.split(pattern)\n" `shouldSatisfy` isRight

  it "parses match as an assignment target" $
    parseSource "match = 5\n" `shouldSatisfy` isRight

  it "parses match as an attribute assignment target" $
    parseSource "self.match = 5\n" `shouldSatisfy` isRight

  it "still parses a match statement" $
    parseSource "match command:\n    case 'go':\n        pass\n" `shouldSatisfy` isRight
