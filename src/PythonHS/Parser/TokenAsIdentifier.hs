module PythonHS.Parser.TokenAsIdentifier (tokenAsIdentifier) where

import Data.Char (isAlpha, isAlphaNum)
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (IdentifierToken))

-- | Treat a token as an identifier NAME when its lexeme is word-like.
-- Keywords qualify too: after a dot, Python's soft keywords (@match@,
-- @case@) are valid attribute names, e.g. @re.match(...). Non-word tokens
-- (operators, brackets, literals, layout tokens) yield 'Nothing'.
tokenAsIdentifier :: Token -> Maybe Token
tokenAsIdentifier token@(Token IdentifierToken _ _) = Just token
tokenAsIdentifier (Token _ lexeme position)
  | isWordLexeme lexeme = Just (Token IdentifierToken lexeme position)
  | otherwise = Nothing
  where
    isWordLexeme text = case text of
      [] -> False
      (firstChar : _) -> (isAlpha firstChar || firstChar == '_') && all isWordChar text
    isWordChar char = isAlphaNum char || char == '_'
