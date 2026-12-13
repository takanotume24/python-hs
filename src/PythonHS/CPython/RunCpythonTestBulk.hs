module PythonHS.CPython.RunCpythonTestBulk (runCpythonTestBulk) where

import PythonHS.CPython.BulkRunConfig (BulkRunConfig (..))
import PythonHS.CPython.CaseId (CaseId)
import PythonHS.CPython.CaseReport (CaseReport)
import PythonHS.CPython.ChunkList (chunkList)
import PythonHS.CPython.RunCaseIds (runCaseIds)
import PythonHS.CPython.RunChunksConcurrently (runChunksConcurrently)
import PythonHS.CPython.WritePassCaseLines (writePassCaseLines)

-- | Run every case in parallel chunks and collect the outcomes in input
-- order. When a pass-file path is given, passing cases are appended there
-- in allowlist form.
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
  pure reports
