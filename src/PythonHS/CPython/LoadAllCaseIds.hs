module PythonHS.CPython.LoadAllCaseIds (loadAllCaseIds) where

import PythonHS.CPython.CaseId (CaseId)
import PythonHS.CPython.ExtractTestCases (extractTestCases)
import PythonHS.CPython.ListCpythonTestFiles (listCpythonTestFiles)
import PythonHS.CPython.ReadFileSafely (readFileSafely)
import System.FilePath ((</>))

-- | Collect every test method from every @test_*.py@ file under the
-- repository's bundled CPython test directory.
loadAllCaseIds :: FilePath -> IO (Either String [CaseId])
loadAllCaseIds repoRoot = do
  testFiles <- listCpythonTestFiles repoRoot
  fileResults <- traverse loadFile testFiles
  case sequence fileResults of
    Left err -> pure (Left err)
    Right perFileCases -> pure (Right (concat perFileCases))
  where
    loadFile relativePath = do
      sourceResult <- readFileSafely (repoRoot </> relativePath)
      pure (extractTestCases relativePath <$> sourceResult)
