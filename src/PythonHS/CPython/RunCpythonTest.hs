module PythonHS.CPython.RunCpythonTest (runCpythonTest) where

import PythonHS.CPython.CaseReport (CaseReport)
import PythonHS.CPython.LoadCaseIds (loadCaseIds)
import PythonHS.CPython.RunCaseIds (runCaseIds)
import PythonHS.CPython.RunCpythonTestConfig (RunCpythonTestConfig (..))

-- | Run every allowlisted CPython test method and collect the outcomes.
runCpythonTest :: RunCpythonTestConfig -> IO (Either String [CaseReport])
runCpythonTest config = do
  caseIdsResult <- loadCaseIds repoRoot (runCpythonTestConfigAllowlistPath config)
  case caseIdsResult of
    Left err -> pure (Left err)
    Right caseIds -> Right <$> runCaseIds config caseIds
  where
    repoRoot = runCpythonTestConfigRepoRoot config
