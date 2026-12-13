module Test.CPython.RunCpythonTestBulkSpec (spec) where

import Data.Maybe (isJust)
import PythonHS.CPython.BulkRunConfig (BulkRunConfig (..))
import PythonHS.CPython.CaseId (CaseId (..))
import PythonHS.CPython.CaseReport (CaseReport (..))
import PythonHS.CPython.RunCpythonTestBulk (runCpythonTestBulk)
import PythonHS.CPython.RunCpythonTestConfig (RunCpythonTestConfig (..))
import PythonHS.TestSupport.WithExampleTimeout (withExampleTimeout)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "runCpythonTestBulk" $ do
  it "runs every case and appends pass lines to the pass file" $ withExampleTimeout $ do
    withSampleRepo $ \root -> do
      let passPath = root </> "pass.txt"
      reports <- runCpythonTestBulk (bulkConfigFor root (Just passPath)) [okCase, badCase]
      map caseReportId reports `shouldBe` [okCase, badCase]
      map isJust (map caseReportFailure reports) `shouldBe` [False, True]
      contents <- readFile passPath
      contents `shouldBe` "third_party/cpython/Lib/test/test_sample.py::T::test_ok\n"

  it "collects results without writing a pass file when no path is given" $ withExampleTimeout $ do
    withSampleRepo $ \root -> do
      reports <- runCpythonTestBulk (bulkConfigFor root Nothing) [okCase, badCase]
      length reports `shouldBe` 2
  where
    okCase =
      CaseId
        { caseIdFile = "third_party/cpython/Lib/test/test_sample.py",
          caseIdClassName = "T",
          caseIdMethodName = "test_ok"
        }

    badCase =
      CaseId
        { caseIdFile = "third_party/cpython/Lib/test/test_sample.py",
          caseIdClassName = "T",
          caseIdMethodName = "test_bad"
        }

    bulkConfigFor root passFilePath =
      BulkRunConfig
        { bulkRunConfigBase =
            RunCpythonTestConfig
              { runCpythonTestConfigRepoRoot = root,
                runCpythonTestConfigAllowlistPath = root </> "unused.allowlist",
                runCpythonTestConfigFileMode = False
              },
          bulkRunConfigJobs = 2,
          bulkRunConfigPassFilePath = passFilePath
        }

    withSampleRepo action =
      withSystemTempDirectory "run-cpython-test-bulk" $ \root -> do
        let testFile = root </> "third_party/cpython/Lib/test/test_sample.py"
        createDirectoryIfMissing True (root </> "third_party/cpython/Lib/test")
        writeFile
          testFile
          ( unlines
              [ "import unittest",
                "",
                "class T(unittest.TestCase):",
                "    def test_ok(self):",
                "        self.assertEqual(1, 1)",
                "    def test_bad(self):",
                "        self.assertEqual(1, 2)"
              ]
          )
        action root
