module PythonHS.Parser.ParseWithStmt (parseWithStmt) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType
  ( TokenType
      ( AsToken,
        ColonToken,
        CommaToken,
        IdentifierToken,
        LParenToken,
        RParenToken
      ),
  )
import PythonHS.Parser.ParseError (ParseError (..))
import PythonHS.Parser.ParseExpr (parseExpr)
import PythonHS.Parser.ParseResult (ParseResult (..))
import PythonHS.Parser.ParseSuite (parseSuite)
import PythonHS.Parser.ParseSuiteConfig (ParseSuiteConfig (..))
import PythonHS.Parser.ParseWithStmtConfig (ParseWithStmtConfig (..))

-- | Parses a @with@ statement. Multiple comma-separated context managers are
-- nested so that @with a as x, b as y:@ behaves like @with a as x: with b as y:@.
-- A tuple target such as @with cm as (a, b):@ is unpacked into a temporary
-- name at the start of the body.
parseWithStmt :: ParseWithStmtConfig -> Either ParseError (ParseResult Stmt)
parseWithStmt config = do
  (contextManager, maybeTargets, afterManager) <- parseManager (parseWithStmtTokenStream config)
  case afterManager of
    Token {tokenType = CommaToken} : afterComma -> do
      innerResult <- parseWithStmt (config {parseWithStmtTokenStream = afterComma})
      pure
        ( ParseResult
            { parseResultValue = withStatement contextManager maybeTargets [parseResultValue innerResult],
              parseResultRemaining = parseResultRemaining innerResult
            }
        )
    Token {tokenType = ColonToken} : afterColon -> do
      suiteResult <- parseSuite (ParseSuiteConfig {parseSuiteStatement = parseWithStmtStatement config, parseSuiteTokenStream = afterColon})
      pure
        ( ParseResult
            { parseResultValue = withStatement contextManager maybeTargets (parseResultValue suiteResult),
              parseResultRemaining = parseResultRemaining suiteResult
            }
        )
    Token {position = pos} : _ -> Left (ExpectedExpression {parseErrorPosition = pos})
    _ -> Left (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})
  where
    withTargetTemporaryName = "__python_hs_with_target__"

    parseManager tokens = do
      exprResult <- parseExpr tokens
      case parseResultRemaining exprResult of
        Token {tokenType = AsToken} : afterAs -> do
          targetResult <- parseAsTargets afterAs
          Right (parseResultValue exprResult, Just (parseResultValue targetResult), parseResultRemaining targetResult)
        rest -> Right (parseResultValue exprResult, Nothing, rest)

    parseAsTargets (Token {tokenType = LParenToken} : rest) =
      collectParenthesizedTargets [] rest
    parseAsTargets (Token {tokenType = IdentifierToken, lexeme = name} : rest) =
      Right (ParseResult {parseResultValue = [name], parseResultRemaining = rest})
    parseAsTargets (Token {position = pos} : _) =
      Left (ExpectedExpression {parseErrorPosition = pos})
    parseAsTargets [] =
      Left (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})

    collectParenthesizedTargets names remaining =
      case remaining of
        Token {tokenType = RParenToken} : rest ->
          Right (ParseResult {parseResultValue = names, parseResultRemaining = rest})
        Token {tokenType = CommaToken} : rest ->
          collectParenthesizedTargets names rest
        Token {tokenType = IdentifierToken, lexeme = name} : rest ->
          collectParenthesizedTargets (names ++ [name]) rest
        Token {position = pos} : _ ->
          Left (ExpectedExpression {parseErrorPosition = pos})
        [] ->
          Left (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})

    withStatement contextManager maybeTargets body =
      WithStmt
        { withStmtContextManager = contextManager,
          withStmtVarName = targetName maybeTargets,
          withStmtBody = targetBody maybeTargets body,
          withStmtPos = parseWithStmtPos config
        }

    targetName Nothing = Nothing
    targetName (Just [singleName]) = Just singleName
    targetName (Just _) = Just withTargetTemporaryName

    targetBody (Just targets@(_ : _ : _)) body =
      AssignUnpackStmt
        { assignUnpackStmtNames = targets,
          assignUnpackStmtValue = IdentifierExpr {identifierExprName = withTargetTemporaryName, identifierExprPos = parseWithStmtPos config},
          assignUnpackStmtPos = parseWithStmtPos config
        }
        : body
    targetBody _ body = body
