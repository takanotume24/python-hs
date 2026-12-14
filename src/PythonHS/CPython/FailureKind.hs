module PythonHS.CPython.FailureKind (failureKind) where

import Data.Char (isSpace)

-- | Reduce a failure message to a stable kind for grouping: the text before
-- the first @(@ or @:@ separator, with surrounding spaces removed. When that
-- prefix would be empty from trimming the whole message, the trimmed message
-- is returned instead.
failureKind :: String -> String
failureKind message
  | null prefix = trimmedMessage
  | otherwise = prefix
  where
    prefix = trim (takeWhile (\character -> character /= '(' && character /= ':') message)
    trimmedMessage = trim message
    trim = reverse . dropWhile isSpace . reverse . dropWhile isSpace
