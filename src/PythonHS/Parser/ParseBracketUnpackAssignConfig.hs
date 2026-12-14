module PythonHS.Parser.ParseBracketUnpackAssignConfig (ParseBracketUnpackAssignConfig (..)) where

import PythonHS.AST.Expr (Expr)
import PythonHS.Lexer.Position (Position)
import PythonHS.Lexer.Token (Token)
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseResult (ParseResult)

-- | Inputs for parsing a bracketed unpack assignment (@[a, b] = value@).
data ParseBracketUnpackAssignConfig = ParseBracketUnpackAssignConfig
  { parseBracketUnpackAssignExpr :: [Token] -> Either ParseError (ParseResult Expr),
    parseBracketUnpackAssignPos :: Position,
    parseBracketUnpackAssignTokenStream :: [Token]
  }
