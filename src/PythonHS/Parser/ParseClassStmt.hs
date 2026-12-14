module PythonHS.Parser.ParseClassStmt (parseClassStmt) where

import Data.Maybe (listToMaybe)
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (AssignToken, ColonToken, CommaToken, DotToken, DoubleStarToken, IdentifierToken, LBraceToken, LBracketToken, LParenToken, RBraceToken, RBracketToken, RParenToken, StarToken))
import PythonHS.Parser.ParseClassStmtConfig (ParseClassStmtConfig (..))
import PythonHS.Parser.ParseError (ParseError (..))
import PythonHS.Parser.ParseResult (ParseResult (..))

parseClassStmt :: ParseClassStmtConfig -> Either ParseError (ParseResult Stmt)
parseClassStmt config =
  let parseSuiteFn = parseClassStmtSuite config
      posClass = parseClassStmtPos config
      className = parseClassStmtName config
      rest = parseClassStmtTokenStream config
   in case rest of
        Token {tokenType = ColonToken} : afterColon ->
          buildClassStmt parseSuiteFn posClass className Nothing afterColon
        Token {tokenType = LParenToken} : afterParen ->
          case parseBaseList afterParen of
            Just (bases, Token {tokenType = RParenToken} : Token {tokenType = ColonToken} : afterColon) ->
              buildClassStmt parseSuiteFn posClass className (listToMaybe bases) afterColon
            _ -> Left (ExpectedExpression {parseErrorPosition = positionAfterParen afterParen})
        Token {position = pos'} : _ -> Left (ExpectedExpression {parseErrorPosition = pos'})
        _ -> Left (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})
  where
    positionAfterParen (Token {position = pos'} : _) = pos'
    positionAfterParen [] = Position {line = 0, column = 0}

    -- A base list is a comma-separated list of dotted names with an optional
    -- trailing comma, e.g. @(A, B,)@ or @()@. The first base is kept; the VM
    -- currently supports single inheritance only. Keyword arguments such as
    -- @metaclass=Meta@ and unpacked bases are skipped.
    parseBaseList tokens@(Token {tokenType = RParenToken} : _) = Just ([], tokens)
    parseBaseList tokens
      | isSkippedBaseArgument tokens =
          case skipBaseArgument tokens of
            Token {tokenType = CommaToken} : afterComma -> parseBaseList afterComma
            afterArgument -> parseBaseList afterArgument
      | otherwise =
          case tokens of
            Token {tokenType = IdentifierToken, lexeme = firstName} : afterFirst ->
              let (baseName, afterName) = collectDottedName firstName afterFirst
               in case afterName of
                    Token {tokenType = CommaToken} : afterComma ->
                      case parseBaseList afterComma of
                        Just (moreBases, afterMore) -> Just (baseName : moreBases, afterMore)
                        Nothing -> Nothing
                    _ -> Just ([baseName], afterName)
            _ -> Nothing

    isSkippedBaseArgument (Token {tokenType = IdentifierToken} : Token {tokenType = AssignToken} : _) = True
    isSkippedBaseArgument (Token {tokenType = StarToken} : _) = True
    isSkippedBaseArgument (Token {tokenType = DoubleStarToken} : _) = True
    isSkippedBaseArgument _ = False

    -- Skip a keyword or unpacked base argument and stop before the next
    -- top-level comma or the closing parenthesis.
    skipBaseArgument = goBracket (0 :: Int)
      where
        goBracket depth (Token {tokenType = LParenToken} : rest) = goBracket (depth + 1) rest
        goBracket depth (Token {tokenType = LBracketToken} : rest) = goBracket (depth + 1) rest
        goBracket depth (Token {tokenType = LBraceToken} : rest) = goBracket (depth + 1) rest
        goBracket depth (Token {tokenType = RParenToken} : rest)
          | depth > 0 = goBracket (depth - 1) rest
        goBracket depth (Token {tokenType = RBracketToken} : rest)
          | depth > 0 = goBracket (depth - 1) rest
        goBracket depth (Token {tokenType = RBraceToken} : rest)
          | depth > 0 = goBracket (depth - 1) rest
        goBracket depth tokens@(Token {tokenType = CommaToken} : _)
          | depth == 0 = tokens
        goBracket depth tokens@(Token {tokenType = RParenToken} : _)
          | depth == 0 = tokens
        goBracket depth (_ : rest) = goBracket depth rest
        goBracket _ [] = []

    collectDottedName firstName (Token {tokenType = DotToken} : Token {tokenType = IdentifierToken, lexeme = nextName} : afterNext) =
      collectDottedName (firstName ++ "." ++ nextName) afterNext
    collectDottedName accumulatedName remainingTokens = (accumulatedName, remainingTokens)

    buildClassStmt parseSuiteFn posClass className maybeBase afterColon = do
      suiteResult <- parseSuiteFn afterColon
      let bodySuite = parseResultValue suiteResult
          finalRest = parseResultRemaining suiteResult
      Right (ParseResult {parseResultValue = ClassDefStmt {classDefStmtName = className, classDefStmtBase = maybeBase, classDefStmtBody = bodySuite, classDefStmtPos = posClass}, parseResultRemaining = finalRest})
