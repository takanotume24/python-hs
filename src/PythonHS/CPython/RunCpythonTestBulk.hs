module PythonHS.CPython.RunCpythonTestBulk (runCpythonTestBulk) where

import PythonHS.CPython.BulkRunConfig (BulkRunConfig (..))
import PythonHS.CPython.CaseId (CaseId)
import PythonHS.CPython.CaseReport (CaseReport)
import PythonHS.CPython.ChunkList (chunkList)
import PythonHS.CPython.RunCaseIds (runCaseIds)
import PythonHS.CPython.RunChunksConcurrently (runChunksConcurrently)
import PythonHS.CPython.WriteFailureCaseLines (writeFailureCaseLines)
import PythonHS.CPython.WritePassCaseLines (writePassCaseLines)

-- | Run every case in parallel chunks and collect the outcomes in input
-- order. When a pass-file path is given, passing cases are appended there
-- in allowlist form; when a failures-file path is given, failing cases are
-- appended there as @caseId<TAB>category<TAB>message@ lines.
runCpythonTestBulk :: BulkRunConfig -> [CaseId] -> IO [CaseReport]
runCpythonTestBulk bulkConfig caseIds = do
  chunkReports <-
    runChunksConcurrently
      (runCaseIds (bulkRunConfigBase bulkConfig))
      (chunkList (bulkRunConfigJobs bulkConfig) caseIds)
  let reports = concat chunkReports
  case bulkRunConfigPassFilePath bulkConfig of
    Just passFilePath -> writePassCaseLines passFilePath reports
    Nothing -> pure ()
  case bulkRunConfigFailuresOutPath bulkConfig of
    Just failuresFilePath -> writeFailureCaseLines failuresFilePath reports
    Nothing -> pure ()
  pure reports
