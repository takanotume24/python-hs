module PythonHS.CPython.WritePassCaseLines (writePassCaseLines) where

import PythonHS.CPython.CaseReport (CaseReport (..))
import PythonHS.CPython.FormatCaseId (formatCaseId)

-- | Append one allowlist-form line per passing case to @path@.
--
-- The file is appended to so that repeated bulk runs accumulate results;
-- duplicate lines are removed when the allowlist is updated.
writePassCaseLines :: FilePath -> [CaseReport] -> IO ()
writePassCaseLines path reports =
  appendFile path (unlines passLines)
  where
    passLines =
      [ formatCaseId caseId
      | CaseReport {caseReportId = caseId, caseReportFailure = Nothing} <- reports
      ]
