module PythonHS.CPython.ParseFailureLine (parseFailureLine) where

import PythonHS.CPython.FailureLine (FailureLine (..))

-- | Parse one line of a failures file. Malformed lines (missing fields or an
-- empty case id or category) yield 'Nothing'. Tabs inside the message are
-- preserved.
parseFailureLine :: String -> Maybe FailureLine
parseFailureLine line = do
  (caseId, rest) <- splitFirstField line
  (category, message) <- splitFirstField rest
  if null caseId || null category
    then Nothing
    else
      Just
        FailureLine
          { failureLineCaseId = caseId,
            failureLineCategory = category,
            failureLineMessage = message
          }
  where
    splitFirstField text =
      case break (== '\t') text of
        (before, '\t' : after) -> Just (before, after)
        _ -> Nothing
