module PythonHS.Parser.ParseIdentifierStmt (parseIdentifierStmt) where

import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Position (Position (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType
  ( TokenType
      ( AssignToken,
        ColonToken,
        CommaToken,
        DefToken,
        DotToken,
        ForToken,
        IdentifierToken,
        WithToken
      ),
  )
import PythonHS.Parser.CollectDottedAssignTarget (collectDottedAssignTarget)
import PythonHS.Parser.ContainsTopLevelCommaBeforeAssign (containsTopLevelCommaBeforeAssign)
import PythonHS.Parser.ParseAnnAssignStmt (parseAnnAssignStmt)
import PythonHS.Parser.ParseAnnAssignStmtConfig (ParseAnnAssignStmtConfig (..))
import PythonHS.Parser.ParseAssignChainStmt (parseAssignChainStmt)
import PythonHS.Parser.ParseAssignChainStmtConfig (ParseAssignChainStmtConfig (..))
import PythonHS.Parser.ParseAugAssignStmt (parseAugAssignStmt)
import PythonHS.Parser.ParseAugAssignStmtConfig (ParseAugAssignStmtConfig (..))
import PythonHS.Parser.ParseError (ParseError (..))
import PythonHS.Parser.ParseExprStatement (parseExprStatement)
import PythonHS.Parser.ParseExprUnpackAssign (parseExprUnpackAssign)
import PythonHS.Parser.ParseExprUnpackAssignConfig (ParseExprUnpackAssignConfig (..))
import PythonHS.Parser.ParseIdentifierStmtConfig (ParseIdentifierStmtConfig (..))
import PythonHS.Parser.ParseResult (ParseResult (..))
import PythonHS.Parser.ParseSubscriptAssignStmt (parseSubscriptAssignStmt)
import PythonHS.Parser.ParseSubscriptAssignStmtConfig (ParseSubscriptAssignStmtConfig (..))
import PythonHS.Parser.ParseTupleValueTail (parseTupleValueTail)
import PythonHS.Parser.ParseUnpackAssign (parseUnpackAssign)
import PythonHS.Parser.ParseUnpackAssignConfig (ParseUnpackAssignConfig (..))

-- | Parses a statement that starts with an identifier token. Kept separate
-- from 'PythonHS.Parser.ParseStatement' so that keyword-led statement parsing
-- stays readable while the many assignment forms live together here.
parseIdentifierStmt :: ParseIdentifierStmtConfig -> Either ParseError (ParseResult Stmt)
parseIdentifierStmt config =
  case tokenStream of
    Token {tokenType = IdentifierToken, lexeme = firstName, position = pos} : Token {tokenType = CommaToken} : rest ->
      case parseExprUnpackAssign (exprUnpackAssignConfig pos) of
        Just statementResult -> statementResult
        Nothing ->
          parseUnpackAssign (ParseUnpackAssignConfig {parseUnpackAssignFirstName = firstName, parseUnpackAssignPos = pos, parseUnpackAssignTokenStream = rest})
    Token {tokenType = IdentifierToken, lexeme = firstName, position = pos} : rest@(Token {tokenType = DotToken} : _)
      | containsTopLevelCommaBeforeAssign rest ->
          case parseExprUnpackAssign (exprUnpackAssignConfig pos) of
            Just statementResult -> statementResult
            Nothing ->
              parseUnpackAssign (ParseUnpackAssignConfig {parseUnpackAssignFirstName = firstName, parseUnpackAssignPos = pos, parseUnpackAssignTokenStream = rest})
    Token {tokenType = IdentifierToken, lexeme = name, position = pos} : Token {tokenType = ColonToken} : rest ->
      parseAnnAssignStmt (ParseAnnAssignStmtConfig {parseAnnAssignStmtExpr = parseExpr, parseAnnAssignStmtName = name, parseAnnAssignStmtPos = pos, parseAnnAssignStmtTokenStream = rest})
    Token {tokenType = IdentifierToken, lexeme = name, position = pos} : Token {tokenType = AssignToken} : rest@(Token {tokenType = IdentifierToken} : Token {tokenType = AssignToken} : _) ->
      parseAssignChainStmt (ParseAssignChainStmtConfig {parseAssignChainStmtFirstName = name, parseAssignChainStmtPos = pos, parseAssignChainStmtTokenStream = rest})
    Token {tokenType = IdentifierToken, lexeme = name, position = pos} : Token {tokenType = AssignToken} : rest -> do
      valueResult <- parseExpr rest
      let valueExpr = parseResultValue valueResult
      (tupleValueExpr, remaining) <- parseTupleValueTail valueExpr (parseResultRemaining valueResult)
      Right (ParseResult {parseResultValue = AssignStmt {assignStmtName = name, assignStmtValue = tupleValueExpr, assignStmtPos = pos}, parseResultRemaining = remaining})
    Token {tokenType = IdentifierToken, lexeme = "async", position = _} : Token {tokenType = nextType} : _
      | nextType `elem` [DefToken, ForToken, WithToken] ->
          parseStatement (drop 1 tokenStream)
    Token {tokenType = IdentifierToken, position = pos} : _ ->
      case parseAugAssignStmt augmentConfig of
        Just statementResult -> statementResult
        Nothing ->
          case parseSubscriptAssignStmt subscriptConfig of
            Just statementResult -> statementResult
            Nothing ->
              case collectDottedAssignTarget tokenStream of
                Just (targetName, valueTokens) -> do
                  valueResult <- parseExpr valueTokens
                  let valueExpr = parseResultValue valueResult
                  (tupleValueExpr, remaining) <- parseTupleValueTail valueExpr (parseResultRemaining valueResult)
                  Right (ParseResult {parseResultValue = AssignStmt {assignStmtName = targetName, assignStmtValue = tupleValueExpr, assignStmtPos = pos}, parseResultRemaining = remaining})
                Nothing ->
                  case parseExprUnpackAssign (exprUnpackAssignConfig pos) of
                    Just statementResult -> statementResult
                    Nothing ->
                      case parseExprStatement tokenStream of
                        Just statementResult -> Right statementResult
                        Nothing -> Left (ExpectedAssignAfterIdentifier {parseErrorPosition = pos})
    _ -> Left (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})
  where
    tokenStream = parseIdentifierStmtTokenStream config
    parseExpr = parseIdentifierStmtParseExpr config
    parseStatement = parseIdentifierStmtParseStatement config

    augmentConfig = ParseAugAssignStmtConfig {parseAugAssignStmtExpr = parseExpr, parseAugAssignStmtTokenStream = tokenStream}
    subscriptConfig = ParseSubscriptAssignStmtConfig {parseSubscriptAssignStmtExpr = parseExpr, parseSubscriptAssignStmtTokenStream = tokenStream}
    exprUnpackAssignConfig position = ParseExprUnpackAssignConfig {parseExprUnpackAssignExpr = parseExpr, parseExprUnpackAssignPos = position, parseExprUnpackAssignTokenStream = tokenStream}
