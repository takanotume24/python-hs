module PythonHS.Parser.ParseCallArguments (parseCallArguments) where

import PythonHS.AST.Expr (Expr)
import PythonHS.Lexer.Position (Position (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (CommaToken, ForToken, RParenToken))
import PythonHS.Parser.ExprPos (exprPos)
import PythonHS.Parser.ParseCallArgument (parseCallArgument)
import PythonHS.Parser.ParseCallArgumentConfig (ParseCallArgumentConfig (..))
import PythonHS.Parser.ParseCallArgumentResult (ParseCallArgumentResult (..))
import PythonHS.Parser.ParseCallArgumentsConfig (ParseCallArgumentsConfig (..))
import PythonHS.Parser.ParseComprehensionTail (parseComprehensionTail)
import PythonHS.Parser.ParseComprehensionTailConfig (ParseComprehensionTailConfig (..))
import PythonHS.Parser.ParseError (ParseError (..))
import PythonHS.Parser.ParseResult (ParseResult (..))

-- | Parse a comma-separated call argument list. A generator expression is
-- accepted as the sole argument (@any(x for x in items)@) and is represented
-- by the existing comprehension expression. Positions in the returned error
-- point at the offending token whenever one is available.
parseCallArguments ::
  ParseCallArgumentsConfig ->
  Either ParseError (ParseResult [Expr])
parseCallArguments config =
  case parseCallArgumentsTokenStream config of
    Token {tokenType = RParenToken} : rest ->
      Right (ParseResult {parseResultValue = [], parseResultRemaining = rest})
    tokenStream -> parseArgumentsTail False [] tokenStream
  where
    parseExpr = parseCallArgumentsExpr config

    parseArgumentsTail seenKeywordArg accArgs tokenStream = do
      argResult <- parseCallArgument (ParseCallArgumentConfig {parseCallArgumentExpr = parseExpr, parseCallArgumentTokenStream = tokenStream})
      let argExpr = parseCallArgumentResultExpr (parseResultValue argResult)
          isKeywordArg = parseCallArgumentResultIsKeyword (parseResultValue argResult)
          mismatchPos = parseCallArgumentResultPos (parseResultValue argResult)
          afterArg = parseResultRemaining argResult
      if seenKeywordArg && not isKeywordArg
        then Left (ExpectedExpression {parseErrorPosition = mismatchPos})
        else case afterArg of
          Token {tokenType = ForToken} : _ -> do
            comprehensionResult <-
              parseComprehensionTail
                ParseComprehensionTailConfig
                  { parseComprehensionTailExpr = parseExpr,
                    parseComprehensionTailValueExpr = argExpr,
                    parseComprehensionTailListPos = exprPos argExpr,
                    parseComprehensionTailClauses = [],
                    parseComprehensionTailClosingToken = RParenToken,
                    parseComprehensionTailTokenStream = afterArg
                  }
            let comprehensionExpr = parseResultValue comprehensionResult
            Right (ParseResult {parseResultValue = accArgs ++ [comprehensionExpr], parseResultRemaining = parseResultRemaining comprehensionResult})
          Token {tokenType = RParenToken} : rest ->
            Right (ParseResult {parseResultValue = accArgs ++ [argExpr], parseResultRemaining = rest})
          Token {tokenType = CommaToken} : rest ->
            case rest of
              Token {tokenType = RParenToken} : afterParen ->
                Right (ParseResult {parseResultValue = accArgs ++ [argExpr], parseResultRemaining = afterParen})
              _ -> parseArgumentsTail (seenKeywordArg || isKeywordArg) (accArgs ++ [argExpr]) rest
          Token {position = pos} : _ -> Left (ExpectedExpression {parseErrorPosition = pos})
          [] -> Left (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})
