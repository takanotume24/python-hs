module PythonHS.Parser.ParseAssignChainStmtConfig (ParseAssignChainStmtConfig (..)) where

import PythonHS.Lexer.Position (Position)
import PythonHS.Lexer.Token (Token)

data ParseAssignChainStmtConfig = ParseAssignChainStmtConfig
  { -- | The first target name, already matched by the caller.
    parseAssignChainStmtFirstName :: String,
    parseAssignChainStmtPos :: Position,
    -- | The token stream starting at the second target (after the first
    -- @name =@ pair), e.g. @b = c = 5@ for @a = b = c = 5@.
    parseAssignChainStmtTokenStream :: [Token]
  }
