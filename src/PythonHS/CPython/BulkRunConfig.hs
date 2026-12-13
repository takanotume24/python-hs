module PythonHS.CPython.BulkRunConfig (BulkRunConfig (..)) where

import PythonHS.CPython.RunCpythonTestConfig (RunCpythonTestConfig)

-- | Configuration for a bulk (parallel) CPython test run.
data BulkRunConfig = BulkRunConfig
  { bulkRunConfigBase :: RunCpythonTestConfig,
    bulkRunConfigJobs :: Int,
    bulkRunConfigPassFilePath :: Maybe FilePath,
    bulkRunConfigFailuresOutPath :: Maybe FilePath
  }
