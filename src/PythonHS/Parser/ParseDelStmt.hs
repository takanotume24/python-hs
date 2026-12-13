module PythonHS.Parser.ParseDelStmt (parseDelStmt) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (CommaToken))
import PythonHS.Parser.ExprPos (exprPos)
import PythonHS.Parser.ParseDelStmtConfig (ParseDelStmtConfig (..))
import PythonHS.Parser.ParseError (ParseError (..))
import PythonHS.Parser.ParseResult (ParseResult (..))

parseDelStmt :: ParseDelStmtConfig -> Either ParseError (ParseResult Stmt)
parseDelStmt config = do
  targetResult <- parseExpr tokenStream
  let firstTarget = parseResultValue targetResult
      afterFirstTarget = parseResultRemaining targetResult
  (extraTargets, afterTargets) <- collectCommaTargets afterFirstTarget
  case firstTarget : extraTargets of
    [onlyTarget] -> singleTargetResult onlyTarget afterFirstTarget
    manyTargets -> manyTargetsResult manyTargets afterTargets
  where
    parseExpr = parseDelStmtExpr config
    pos = parseDelStmtPos config
    tokenStream = parseDelStmtTokenStream config

    collectCommaTargets (Token {tokenType = CommaToken} : rest) = do
      exprResult <- parseExpr rest
      let expr = parseResultValue exprResult
      (moreTargets, afterMore) <- collectCommaTargets (parseResultRemaining exprResult)
      Right (expr : moreTargets, afterMore)
    collectCommaTargets tokens = Right ([], tokens)

    singleTargetResult target remaining =
      case target of
        targetValue@IndexExpr {} ->
          Right
            ParseResult
              { parseResultValue = DeleteSubscriptStmt {deleteSubscriptStmtTarget = targetValue, deleteSubscriptStmtPos = exprPos targetValue},
                parseResultRemaining = remaining
              }
        targetValue@SliceExpr {} ->
          Right
            ParseResult
              { parseResultValue = DeleteSubscriptStmt {deleteSubscriptStmtTarget = targetValue, deleteSubscriptStmtPos = exprPos targetValue},
                parseResultRemaining = remaining
              }
        IdentifierExpr {identifierExprName = name} ->
          Right
            ParseResult
              { parseResultValue = DeleteStmt {deleteStmtTarget = name, deleteStmtPos = pos},
                parseResultRemaining = remaining
              }
        _ -> Left (ExpectedExpression {parseErrorPosition = pos})

    manyTargetsResult targets remaining =
      case traverse targetName targets of
        Just names ->
          Right
            ParseResult
              { parseResultValue = DeleteManyStmt {deleteManyStmtTargets = names, deleteManyStmtPos = pos},
                parseResultRemaining = remaining
              }
        Nothing -> Left (ExpectedExpression {parseErrorPosition = pos})
      where
        targetName (IdentifierExpr {identifierExprName = name}) = Just name
        targetName _ = Nothing
