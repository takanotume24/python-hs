module PythonHS.Lexer.ScanTripleQuotedFString (scanTripleQuotedFString) where

import Data.List (isPrefixOf)
import PythonHS.Lexer.TripleQuotedStringResult (TripleQuotedStringResult (..))

-- | Scans a triple-quoted f-string such as @f'''...'''@ or @rf"""..."""@.
--
-- Interpolation braces may contain newlines and quotes; only the closing
-- triple quote at brace depth zero terminates the literal. Escaped characters
-- are kept verbatim so that the parser can interpret them later.
scanTripleQuotedFString :: String -> Maybe TripleQuotedStringResult
scanTripleQuotedFString source =
  case source of
    rawPrefix : fPrefix : quote1 : quote2 : quote3 : rest
      | isRawFStringPrefix rawPrefix fPrefix && isTripleQuote quote1 quote2 quote3 ->
          buildResult [rawPrefix, fPrefix, quote1, quote2, quote3] quote1 rest
    prefix : quote1 : quote2 : quote3 : rest
      | isFStringPrefix prefix && isTripleQuote quote1 quote2 quote3 ->
          buildResult [prefix, quote1, quote2, quote3] quote1 rest
    _ -> Nothing
  where
    isFStringPrefix character = character == 'f' || character == 'F'
    isRawFStringPrefix first second =
      (first == 'r' || first == 'R') && (second == 'f' || second == 'F')
        || (first == 'f' || first == 'F') && (second == 'r' || second == 'R')
    isTripleQuote first second third =
      first == second && second == third && (first == '"' || first == '\'')

    buildResult openingPrefix quote rest =
      case scanBody [quote, quote, quote] 0 [] rest of
        Just (content, remaining) ->
          let consumed = openingPrefix ++ content ++ [quote, quote, quote]
           in Just
                TripleQuotedStringResult
                  { tripleQuotedStringResultContent = content,
                    tripleQuotedStringResultRemaining = remaining,
                    tripleQuotedStringResultLineCount = length (filter (== '\n') consumed),
                    tripleQuotedStringResultEndColumn = 1 + lastLineLength consumed
                  }
        Nothing -> Nothing

    scanBody _ _ _ [] = Nothing
    scanBody delimiter depth acc remaining
      | depth == 0 && delimiter `isPrefixOf` remaining =
          Just (reverse acc, drop (length delimiter) remaining)
      | otherwise =
          case remaining of
            [] -> Nothing
            '\\' : escaped : rest -> scanBody delimiter depth (escaped : '\\' : acc) rest
            '{' : '{' : rest | depth == 0 -> scanBody delimiter depth ('{' : '{' : acc) rest
            '{' : rest -> scanBody delimiter (depth + 1) ('{' : acc) rest
            '}' : rest | depth > 0 -> scanBody delimiter (depth - 1) ('}' : acc) rest
            character : rest -> scanBody delimiter depth (character : acc) rest

    lastLineLength text =
      case break (== '\n') (reverse text) of
        (lastLine, _) -> length lastLine
