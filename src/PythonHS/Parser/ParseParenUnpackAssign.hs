module PythonHS.Parser.ParseParenUnpackAssign (parseParenUnpackAssign) where

import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (AssignToken, CommaToken, DotToken, IdentifierToken, LParenToken, RParenToken))
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseParenUnpackAssignConfig (ParseParenUnpackAssignConfig (..))
import PythonHS.Parser.ParseResult (ParseResult (..))
import PythonHS.Parser.ParseTupleValueTail (parseTupleValueTail)

-- | Parse @(a, b) = value@ (and the trailing-comma form @(a,) = value@) into
-- an unpack assignment. Targets may be dotted names such as @self.value@.
-- Returns 'Nothing' when the stream is not a parenthesized unpack target, so
-- that grouped expression statements still fall through to the expression
-- parser.
parseParenUnpackAssign :: ParseParenUnpackAssignConfig -> Maybe (Either ParseError (ParseResult Stmt))
parseParenUnpackAssign config =
  case collectParenUnpackTarget (parseParenUnpackAssignTokenStream config) of
    Just (targetNames, valueTokens) -> Just $ do
      valueResult <- parseParenUnpackAssignExpr config valueTokens
      (tupleValueExpr, remaining) <- parseTupleValueTail (parseResultValue valueResult) (parseResultRemaining valueResult)
      Right
        ParseResult
          { parseResultValue =
              AssignUnpackStmt
                { assignUnpackStmtNames = targetNames,
                  assignUnpackStmtValue = tupleValueExpr,
                  assignUnpackStmtPos = parseParenUnpackAssignPos config
                },
            parseResultRemaining = remaining
          }
    Nothing -> Nothing
  where
    collectParenUnpackTarget inputTokens =
      case inputTokens of
        Token {tokenType = LParenToken} : rest -> collectFirstTarget rest
        _ -> Nothing

    collectFirstTarget tokens = do
      (firstName, afterName) <- collectTargetName tokens
      case afterName of
        Token {tokenType = CommaToken} : afterComma ->
          case afterComma of
            Token {tokenType = RParenToken} : Token {tokenType = AssignToken} : valueTokens ->
              Just ([firstName], valueTokens)
            _ -> collectRest [firstName] afterComma
        _ -> Nothing

    collectRest collected tokens = do
      (nextName, afterName) <- collectTargetName tokens
      case afterName of
        Token {tokenType = CommaToken} : afterComma ->
          case afterComma of
            Token {tokenType = RParenToken} : Token {tokenType = AssignToken} : valueTokens ->
              Just (collected ++ [nextName], valueTokens)
            _ -> collectRest (collected ++ [nextName]) afterComma
        Token {tokenType = RParenToken} : Token {tokenType = AssignToken} : valueTokens ->
          Just (collected ++ [nextName], valueTokens)
        _ -> Nothing

    collectTargetName (Token {tokenType = IdentifierToken, lexeme = name} : rest) =
      Just (collectDottedName name rest)
    collectTargetName _ = Nothing

    collectDottedName name (Token {tokenType = DotToken} : Token {tokenType = IdentifierToken, lexeme = attr} : rest) =
      collectDottedName (name ++ "." ++ attr) rest
    collectDottedName name rest = (name, rest)
