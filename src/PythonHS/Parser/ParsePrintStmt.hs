module PythonHS.Parser.ParsePrintStmt (parsePrintStmt) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (CommaToken, DedentToken, EOFToken, LParenToken, NewlineToken, RParenToken))
import PythonHS.Parser.DesugarStarredTuple (desugarStarredTuple)
import PythonHS.Parser.ParseCallArgument (parseCallArgument)
import PythonHS.Parser.ParseCallArgumentConfig (ParseCallArgumentConfig (..))
import PythonHS.Parser.ParseCallArgumentResult (ParseCallArgumentResult (..))
import PythonHS.Parser.ParseError (ParseError (..))
import PythonHS.Parser.ParsePrintStmtConfig (ParsePrintStmtConfig (..))
import PythonHS.Parser.ParseResult (ParseResult (..))

-- | Parse a @print@ statement. The parenthesized expression form is tried
-- first so @print (1, 2, 3)[0]@ and singleton tuples keep the Python 2
-- semantics. When the expression parse stops before the statement end (as in
-- @print(value, file=out)@), the call form accepts keyword arguments and keeps
-- only the positional values.
parsePrintStmt :: ParsePrintStmtConfig -> Either ParseError (ParseResult Stmt)
parsePrintStmt config =
  case parsePrintStmtTokenStream config of
    tokens@(Token {tokenType = LParenToken} : afterParen) ->
      case parsePrintStmtExpr config tokens of
        Right valueResult
          | isStatementEnd (parseResultRemaining valueResult) ->
              Right (parseResultWith (PrintStmt {printStmtValue = parseResultValue valueResult, printStmtPos = pos}) (parseResultRemaining valueResult))
        _ -> do
          (positionalArgs, remaining) <- parsePrintCallArgs afterParen
          Right (parseResultWith (PrintStmt {printStmtValue = printCallExpr positionalArgs, printStmtPos = pos}) remaining)
    rest -> do
      valueResult <- parsePrintStmtExpr config rest
      Right (parseResultWith (PrintStmt {printStmtValue = parseResultValue valueResult, printStmtPos = pos}) (parseResultRemaining valueResult))
  where
    pos = parsePrintStmtPos config

    parseResultWith value remaining = ParseResult {parseResultValue = value, parseResultRemaining = remaining}

    isStatementEnd [] = True
    isStatementEnd (Token {tokenType = token} : _) = token `elem` [NewlineToken, EOFToken, DedentToken]

    parsePrintCallArgs = goPrintArgs []
      where
        goPrintArgs collected tokens =
          case tokens of
            Token {tokenType = RParenToken} : afterParen -> Right (collected, afterParen)
            _ -> do
              argResult <- parseCallArgument (ParseCallArgumentConfig {parseCallArgumentExpr = parsePrintStmtExpr config, parseCallArgumentTokenStream = tokens})
              let argValue = parseCallArgumentResultExpr (parseResultValue argResult)
                  isKeyword = parseCallArgumentResultIsKeyword (parseResultValue argResult)
                  collectedAfter = if isKeyword then collected else collected ++ [argValue]
              case parseResultRemaining argResult of
                Token {tokenType = RParenToken} : afterParen -> Right (collectedAfter, afterParen)
                Token {tokenType = CommaToken} : afterComma ->
                  case afterComma of
                    Token {tokenType = RParenToken} : afterParen -> Right (collectedAfter, afterParen)
                    _ -> goPrintArgs collectedAfter afterComma
                Token {position = errorPos} : _ -> Left (ExpectedExpression {parseErrorPosition = errorPos})
                [] -> Left (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})

    printCallExpr [] = TupleExpr {tupleExprItems = [], tupleExprPos = pos}
    printCallExpr [singleArg] = singleArg
    printCallExpr positionalArgs = desugarStarredTuple pos positionalArgs
