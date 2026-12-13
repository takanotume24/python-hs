module PythonHS.Parser.ContainsTopLevelCommaBeforeAssign (containsTopLevelCommaBeforeAssign) where

import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (AssignToken, CommaToken, LBraceToken, LBracketToken, LParenToken, NewlineToken, RBraceToken, RBracketToken, RParenToken))

-- | True when a top-level comma appears before the next top-level @=@ or
-- newline. Used to decide whether an identifier-led statement is an unpack
-- assignment such as @self.a, self.b = ...@ rather than an expression or a
-- single dotted assignment.
containsTopLevelCommaBeforeAssign :: [Token] -> Bool
containsTopLevelCommaBeforeAssign tokens = go 0 tokens
  where
    openBrackets = [LParenToken, LBracketToken, LBraceToken]
    closeBrackets = [RParenToken, RBracketToken, RBraceToken]
    go :: Int -> [Token] -> Bool
    go _ [] = False
    go depth (token : rest)
      | tokenType token `elem` openBrackets = go (depth + 1) rest
      | tokenType token `elem` closeBrackets = go (depth - 1) rest
      | depth == 0 && tokenType token == CommaToken = True
      | depth == 0 && (tokenType token == AssignToken || tokenType token == NewlineToken) = False
      | otherwise = go depth rest
