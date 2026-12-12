module PythonHS.Parser.ParseTupleValueTail (parseTupleValueTail) where

import PythonHS.AST.Expr (Expr (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (CommaToken, NewlineToken))
import PythonHS.Parser.ExprPos (exprPos)
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseExpr (parseExpr)
import PythonHS.Parser.ParseResult (ParseResult (..))

-- | Parses the comma-separated tail of a tuple-style statement value and
-- folds it together with the first expression into a @TupleExpr@. Returns
-- the first expression unchanged when no commas follow.
parseTupleValueTail :: Expr -> [Token] -> Either ParseError (Expr, [Token])
parseTupleValueTail firstExpr tokens = do
  (extraExprs, remaining) <- collectTail tokens
  let tupleExpr =
        if null extraExprs
          then firstExpr
          else TupleExpr {tupleExprItems = firstExpr : extraExprs, tupleExprPos = exprPos firstExpr}
  Right (tupleExpr, remaining)
  where
    collectTail (Token {tokenType = CommaToken} : rest) =
      case rest of
        Token {tokenType = NewlineToken} : afterNewline -> Right ([], afterNewline)
        [] -> Right ([], [])
        _ -> do
          itemResult <- parseExpr rest
          let itemExpr = parseResultValue itemResult
          (moreItems, moreRemaining) <- collectTail (parseResultRemaining itemResult)
          Right (itemExpr : moreItems, moreRemaining)
    collectTail other = Right ([], other)
