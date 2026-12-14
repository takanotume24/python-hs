module PythonHS.Parser.ParseBracketUnpackAssign (parseBracketUnpackAssign) where

import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (AssignToken, CommaToken, IdentifierToken, LBracketToken, RBracketToken))
import PythonHS.Parser.ParseBracketUnpackAssignConfig (ParseBracketUnpackAssignConfig (..))
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseResult (ParseResult (..))
import PythonHS.Parser.ParseTupleValueTail (parseTupleValueTail)

-- | Parse @[a, b] = value@ into an unpack assignment. Returns 'Nothing' when
-- the stream is not a bracketed unpack target, so that list-display
-- expression statements still fall through to the expression parser.
parseBracketUnpackAssign :: ParseBracketUnpackAssignConfig -> Maybe (Either ParseError (ParseResult Stmt))
parseBracketUnpackAssign config =
  case collectBracketUnpackTarget (parseBracketUnpackAssignTokenStream config) of
    Just (targetNames, valueTokens) -> Just $ do
      valueResult <- parseBracketUnpackAssignExpr config valueTokens
      (tupleValueExpr, remaining) <- parseTupleValueTail (parseResultValue valueResult) (parseResultRemaining valueResult)
      Right
        ParseResult
          { parseResultValue =
              AssignUnpackStmt
                { assignUnpackStmtNames = targetNames,
                  assignUnpackStmtValue = tupleValueExpr,
                  assignUnpackStmtPos = parseBracketUnpackAssignPos config
                },
            parseResultRemaining = remaining
          }
    Nothing -> Nothing
  where
    collectBracketUnpackTarget inputTokens =
      case inputTokens of
        Token {tokenType = LBracketToken} : rest -> goBracket rest []
        _ -> Nothing
      where
        goBracket (Token {tokenType = IdentifierToken, lexeme = name} : Token {tokenType = CommaToken} : rest) acc =
          goBracket rest (acc ++ [name])
        goBracket (Token {tokenType = IdentifierToken, lexeme = name} : Token {tokenType = RBracketToken} : Token {tokenType = AssignToken} : valueTokens) acc =
          Just (acc ++ [name], valueTokens)
        goBracket _ _ = Nothing
