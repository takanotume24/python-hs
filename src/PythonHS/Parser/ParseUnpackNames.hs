module PythonHS.Parser.ParseUnpackNames (parseUnpackNames) where

import PythonHS.Lexer.Position (Position (..))
import PythonHS.Lexer.Token (Token (..))
import PythonHS.Lexer.TokenType
  ( TokenType
      ( AssignToken,
        CommaToken,
        DotToken,
        IdentifierToken
      ),
  )
import PythonHS.Parser.ParseError (ParseError (..))
import PythonHS.Parser.ParseResult (ParseResult (..))
import PythonHS.Parser.ParseUnpackNamesConfig (ParseUnpackNamesConfig (..))
import PythonHS.Parser.TokenAsIdentifier (tokenAsIdentifier)

parseUnpackNames :: ParseUnpackNamesConfig -> Either ParseError (ParseResult [String])
parseUnpackNames config =
  let acc = unpackNamesAcc config
   in case unpackNamesTokens config of
        -- A leading dot continues the last accumulated name, e.g. the seed
        -- @self@ plus @.func@ yields @self.func@.
        Token {tokenType = DotToken} : nameToken : restTokens
          | Just attrIdent <- tokenAsIdentifier nameToken,
            Token {lexeme = attr} <- attrIdent,
            (seededName : earlierNames) <- reverse acc ->
              parseUnpackNames
                ParseUnpackNamesConfig
                  { unpackNamesAcc = reverse ((seededName ++ "." ++ attr) : earlierNames),
                    unpackNamesTokens = restTokens
                  }
        Token {tokenType = CommaToken} : restTokens ->
          parseUnpackNames (ParseUnpackNamesConfig {unpackNamesAcc = acc, unpackNamesTokens = restTokens})
        Token {tokenType = IdentifierToken, lexeme = firstName} : restTokens ->
          let (name, afterName) = collectDottedName firstName restTokens
           in case afterName of
                Token {tokenType = CommaToken} : afterComma ->
                  parseUnpackNames (ParseUnpackNamesConfig {unpackNamesAcc = acc ++ [name], unpackNamesTokens = afterComma})
                _ -> Right (ParseResult {parseResultValue = acc ++ [name], parseResultRemaining = afterName})
        -- Trailing comma before '=' (e.g. @warn, = warns@) ends the name
        -- list; the remaining tokens still start with the assign token.
        Token {tokenType = AssignToken} : _ ->
          Right (ParseResult {parseResultValue = acc, parseResultRemaining = unpackNamesTokens config})
        Token {position = pos'} : _ ->
          Left (ExpectedExpression {parseErrorPosition = pos'})
        _ ->
          Left (ExpectedExpression {parseErrorPosition = Position {line = 0, column = 0}})
  where
    -- Dotted targets such as @self.func@ are collected into a single name;
    -- a keyword after the dot is the attribute name (soft keywords qualify).
    collectDottedName name (Token {tokenType = DotToken} : nameToken : rest)
      | Just attrIdent <- tokenAsIdentifier nameToken,
        Token {lexeme = attr} <- attrIdent =
          collectDottedName (name ++ "." ++ attr) rest
    collectDottedName name rest = (name, rest)
