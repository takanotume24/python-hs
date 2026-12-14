module PythonHS.Parser.ParseIdentifierStmtConfig (ParseIdentifierStmtConfig (..)) where

import PythonHS.AST.Expr (Expr)
import PythonHS.AST.Stmt (Stmt)
import PythonHS.Lexer.Token (Token)
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseResult (ParseResult)

data ParseIdentifierStmtConfig = ParseIdentifierStmtConfig
  { parseIdentifierStmtParseExpr :: [Token] -> Either ParseError (ParseResult Expr),
    parseIdentifierStmtParseStatement :: [Token] -> Either ParseError (ParseResult Stmt),
    parseIdentifierStmtTokenStream :: [Token]
  }
