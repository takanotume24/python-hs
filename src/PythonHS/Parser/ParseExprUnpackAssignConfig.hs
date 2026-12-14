module PythonHS.Parser.ParseExprUnpackAssignConfig (ParseExprUnpackAssignConfig (..)) where

import PythonHS.AST.Expr (Expr)
import PythonHS.Lexer.Position (Position)
import PythonHS.Lexer.Token (Token)
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseResult (ParseResult)

data ParseExprUnpackAssignConfig = ParseExprUnpackAssignConfig
  { parseExprUnpackAssignExpr :: [Token] -> Either ParseError (ParseResult Expr),
    parseExprUnpackAssignPos :: Position,
    parseExprUnpackAssignTokenStream :: [Token]
  }
