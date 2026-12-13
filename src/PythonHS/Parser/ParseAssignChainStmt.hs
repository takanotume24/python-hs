module PythonHS.Parser.ParseAssignChainStmt (parseAssignChainStmt) where

import PythonHS.AST.Stmt (Stmt (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (AssignToken, IdentifierToken))
import PythonHS.Parser.ParseAssignChainStmtConfig (ParseAssignChainStmtConfig (..))
import PythonHS.Parser.ParseError (ParseError)
import PythonHS.Parser.ParseExpr (parseExpr)
import PythonHS.Parser.ParseResult (ParseResult (..))

-- | Parses a chained assignment such as @a = b = 5@ after the first
-- @name =@ pair has been matched. Every @name =@ pair before the final
-- value expression becomes a target; the value is parsed exactly once.
parseAssignChainStmt :: ParseAssignChainStmtConfig -> Either ParseError (ParseResult Stmt)
parseAssignChainStmt config = do
  let firstName = parseAssignChainStmtFirstName config
      pos = parseAssignChainStmtPos config
      rest = parseAssignChainStmtTokenStream config
      (extraTargets, valueTokens) = collectChainTargets rest
  valueResult <- parseExpr valueTokens
  let valueExpr = parseResultValue valueResult
      chainStmt =
        AssignChainStmt
          { assignChainStmtTargets = firstName : extraTargets,
            assignChainStmtValue = valueExpr,
            assignChainStmtPos = pos
          }
  Right (ParseResult {parseResultValue = chainStmt, parseResultRemaining = parseResultRemaining valueResult})
  where
    collectChainTargets (Token {tokenType = IdentifierToken, lexeme = name} : Token {tokenType = AssignToken} : moreTokens) =
      let (moreTargets, finalTokens) = collectChainTargets moreTokens
       in (name : moreTargets, finalTokens)
    collectChainTargets valueTokens = ([], valueTokens)
