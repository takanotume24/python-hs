module PythonHS.Parser.ParseForTargets (parseForTargets) where

import PythonHS.Lexer.Position (Position (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType
  ( TokenType
      ( CaseToken,
        CommaToken,
        IdentifierToken,
        LBracketToken,
        LParenToken,
        MatchToken,
        RBracketToken,
        RParenToken
      ),
  )
import PythonHS.Parser.ParseError (ParseError (..))
import PythonHS.Parser.ParseResult (ParseResult (..))

-- | Parses the target list of a @for@ statement. Supported forms are a bare
-- name (@for x in ...@), a comma-separated list (@for x, y in ...@), and a
-- parenthesized or bracketed list (@for (x, y) in ...@). The soft keywords
-- @match@ and @case@ are accepted as ordinary target names.
parseForTargets :: [Token] -> Either ParseError (ParseResult [String])
parseForTargets tokens =
  case tokens of
    Token {tokenType = tokenType, lexeme = firstName} : rest
      | isTargetName tokenType -> Right (collectBareTargets [firstName] rest)
    Token {tokenType = LParenToken} : rest ->
      collectDelimitedTargets RParenToken [] rest
    Token {tokenType = LBracketToken} : rest ->
      collectDelimitedTargets RBracketToken [] rest
    Token {position = pos} : _ -> Left (ExpectedExpression {parseErrorPosition = pos})
    [] -> Left (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})
  where
    isTargetName tokenType = tokenType `elem` [IdentifierToken, MatchToken, CaseToken]

    collectBareTargets names (Token {tokenType = CommaToken} : Token {tokenType = tokenType, lexeme = nextName} : rest)
      | isTargetName tokenType = collectBareTargets (names ++ [nextName]) rest
    collectBareTargets names rest =
      ParseResult {parseResultValue = names, parseResultRemaining = rest}

    collectDelimitedTargets closing names remaining =
      case remaining of
        Token {tokenType = tokenType} : rest
          | tokenType == closing ->
              Right (ParseResult {parseResultValue = names, parseResultRemaining = rest})
          | tokenType == CommaToken ->
              collectDelimitedTargets closing names rest
        Token {tokenType = tokenType, lexeme = name} : rest
          | isTargetName tokenType ->
              collectDelimitedTargets closing (names ++ [name]) rest
        Token {position = pos} : _ -> Left (ExpectedExpression {parseErrorPosition = pos})
        [] -> Left (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})
