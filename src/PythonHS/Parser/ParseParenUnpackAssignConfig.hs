module PythonHS.Parser.ParseParenUnpackAssignConfig (ParseParenUnpackAssignConfig (..)) where

import PythonHS.AST.Expr (Expr)
import PythonHS.Lexer.Position (Position)
import PythonHS.Lexer.Token (Token)
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseResult (ParseResult)

-- | Inputs for parsing a parenthesized unpack assignment
-- (@(a, b) = value@).
data ParseParenUnpackAssignConfig = ParseParenUnpackAssignConfig
  { parseParenUnpackAssignExpr :: [Token] -> Either ParseError (ParseResult Expr),
    parseParenUnpackAssignPos :: Position,
    parseParenUnpackAssignTokenStream :: [Token]
  }
