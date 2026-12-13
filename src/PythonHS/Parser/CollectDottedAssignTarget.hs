module PythonHS.Parser.CollectDottedAssignTarget (collectDottedAssignTarget) where

import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType (TokenType (AssignToken, DotToken, IdentifierToken))
import PythonHS.Parser.TokenAsIdentifier (tokenAsIdentifier)

-- | Collect a dotted assignment target such as @self.case@ before @=@.
-- A keyword after the dot is the attribute name, e.g. @self.case = ...@.
collectDottedAssignTarget :: [Token] -> Maybe (String, [Token])
collectDottedAssignTarget inputTokens =
  case inputTokens of
    Token {tokenType = IdentifierToken, lexeme = firstName} : rest -> goDotted firstName rest
    _ -> Nothing
  where
    goDotted targetName (Token {tokenType = DotToken} : nameToken : rest)
      | Just attrIdent <- tokenAsIdentifier nameToken,
        Token {lexeme = attr} <- attrIdent =
          goDotted (targetName ++ "." ++ attr) rest
    goDotted targetName (Token {tokenType = AssignToken} : valueTokens) = Just (targetName, valueTokens)
    goDotted _ _ = Nothing
