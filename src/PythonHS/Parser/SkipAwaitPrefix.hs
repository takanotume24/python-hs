module PythonHS.Parser.SkipAwaitPrefix (skipAwaitPrefix) where

import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (IdentifierToken))

-- | Strip an @await@ prefix before an expression. The python-hs VM runs
-- functions synchronously, so @await expr@ denotes the value of @expr@.
skipAwaitPrefix :: [Token] -> [Token]
skipAwaitPrefix (Token {tokenType = IdentifierToken, lexeme = "await"} : rest) = rest
skipAwaitPrefix tokens = tokens
