module PythonHS.Parser.RenderParseErrorWithSource (renderParseErrorWithSource) where

import Data.Char (isSpace)
import PythonHS.Lexer.Position (Position (..))
import PythonHS.Parser.ParseError (ParseError (..))

-- | Render a parse error together with the offending source line so that a
-- failure message alone shows which construct could not be parsed.
--
-- The position is included by 'show'; the source line is appended as
-- @ at: <line>@. When the position falls outside the source (or points at a
-- blank line), only the plain error is returned.
renderParseErrorWithSource :: String -> ParseError -> String
renderParseErrorWithSource source parseError =
  case sourceLineFor (parseErrorPosition parseError) of
    Just renderedLine -> show parseError ++ " at: " ++ renderedLine
    Nothing -> show parseError
  where
    sourceLineFor Position {line = lineNumber} = do
      lineText <- lookupLine lineNumber (lines source)
      let trimmedLine = trimEnd (dropWhile isSpace lineText)
      if null trimmedLine then Nothing else Just trimmedLine

    lookupLine lineNumber sourceLines
      | lineNumber < 1 = Nothing
      | otherwise =
          case drop (lineNumber - 1) sourceLines of
            candidate : _ -> Just candidate
            [] -> Nothing

    trimEnd = reverse . dropWhile isSpace . reverse
