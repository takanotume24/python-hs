module PythonHS.CPython.WriteFailureCaseLines (writeFailureCaseLines) where

import PythonHS.CPython.CaseFailure (CaseFailure (..))
import PythonHS.CPython.CaseFailureCategoryLabel (caseFailureCategoryLabel)
import PythonHS.CPython.CaseReport (CaseReport (..))
import PythonHS.CPython.FormatCaseId (formatCaseId)

-- | Append one tab-separated line per failing case to @path@, in the form
-- @caseId<TAB>category<TAB>message@. Newlines and tabs inside the failure
-- message are replaced with spaces so that each case occupies exactly one
-- line.
--
-- The file is appended to so that repeated bulk runs accumulate results.
writeFailureCaseLines :: FilePath -> [CaseReport] -> IO ()
writeFailureCaseLines path reports =
  appendFile path (unlines failureLines)
  where
    failureLines =
      [ formatCaseId caseId ++ "\t" ++ categoryLabel ++ "\t" ++ sanitizeMessage message
      | CaseReport {caseReportId = caseId, caseReportFailure = Just CaseFailure {caseFailureCategory = category, caseFailureMessage = message}} <- reports,
        let categoryLabel = caseFailureCategoryLabel category
      ]

    sanitizeMessage = map sanitizeCharacter
      where
        sanitizeCharacter character
          | character == '\n' || character == '\r' || character == '\t' = ' '
          | otherwise = character
