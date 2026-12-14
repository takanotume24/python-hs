module PythonHS.Parser.ParsePrintStmtConfig (ParsePrintStmtConfig (..)) where

import PythonHS.AST.Expr (Expr)
import PythonHS.Lexer.Position (Position)
import PythonHS.Lexer.Token (Token)
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseResult (ParseResult)

-- | Inputs for parsing a @print@ statement after the @print@ token.
data ParsePrintStmtConfig = ParsePrintStmtConfig
  { parsePrintStmtExpr :: [Token] -> Either ParseError (ParseResult Expr),
    parsePrintStmtPos :: Position,
    parsePrintStmtTokenStream :: [Token]
  }
