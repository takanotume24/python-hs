module PythonHS.Parser.ParseCallArgumentsConfig (ParseCallArgumentsConfig (..)) where

import PythonHS.AST.Expr (Expr)
import PythonHS.Lexer.Token (Token)
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseResult (ParseResult)

-- | Inputs for parsing the argument list of a call after its opening
-- parenthesis.
data ParseCallArgumentsConfig = ParseCallArgumentsConfig
  { parseCallArgumentsExpr :: [Token] -> Either ParseError (ParseResult Expr),
    parseCallArgumentsTokenStream :: [Token]
  }
