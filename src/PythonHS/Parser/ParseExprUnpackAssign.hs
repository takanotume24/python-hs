module PythonHS.Parser.ParseExprUnpackAssign (parseExprUnpackAssign) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (AssignToken, CommaToken))
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseExprUnpackAssignConfig (ParseExprUnpackAssignConfig (..))
import PythonHS.Parser.ParseResult (ParseResult (..))
import PythonHS.Parser.ParseTupleValueTail (parseTupleValueTail)

-- | Parses an unpack assignment whose targets include a subscript, such as
-- @values[i], values[j] = values[j], values[i]@. Returns 'Nothing' when the
-- statement is not such an assignment, so that name-only unpack assignments
-- and ordinary expression statements keep their existing parsers.
parseExprUnpackAssign :: ParseExprUnpackAssignConfig -> Maybe (Either ParseError (ParseResult Stmt))
parseExprUnpackAssign config = do
  (targets, valueTokens) <- collectTargets [] (parseExprUnpackAssignTokenStream config)
  if length targets < 2 || not (any containsSubscript targets)
    then Nothing
    else Just $ do
      valueResult <- parseExpr valueTokens
      (tupleValueExpr, remaining) <- parseTupleValueTail (parseResultValue valueResult) (parseResultRemaining valueResult)
      Right
        ParseResult
          { parseResultValue =
              SubscriptAssignStmt
                { subscriptAssignStmtTarget =
                    TupleExpr
                      { tupleExprItems = targets,
                        tupleExprPos = parseExprUnpackAssignPos config
                      },
                  subscriptAssignStmtValue = tupleValueExpr,
                  subscriptAssignStmtPos = parseExprUnpackAssignPos config
                },
            parseResultRemaining = remaining
          }
  where
    parseExpr = parseExprUnpackAssignExpr config

    collectTargets collected tokens =
      case parseExpr tokens of
        Left _ -> Nothing
        Right targetResult ->
          let target = parseResultValue targetResult
              afterTarget = parseResultRemaining targetResult
           in if isAssignableTarget target
                then
                  case afterTarget of
                    Token {tokenType = CommaToken} : afterComma ->
                      case afterComma of
                        Token {tokenType = AssignToken} : valueTokens ->
                          Just (collected ++ [target], valueTokens)
                        _ -> collectTargets (collected ++ [target]) afterComma
                    Token {tokenType = AssignToken} : valueTokens ->
                      Just (collected ++ [target], valueTokens)
                    _ -> Nothing
                else Nothing

    isAssignableTarget target =
      case target of
        IdentifierExpr {} -> True
        IndexExpr {} -> True
        SliceExpr {} -> True
        GetAttrExpr {} -> True
        _ -> False

    containsSubscript target =
      case target of
        IndexExpr {} -> True
        SliceExpr {} -> True
        GetAttrExpr {getAttrExprObj = obj} -> containsSubscript obj
        _ -> False
