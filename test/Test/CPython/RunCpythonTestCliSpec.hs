module Test.CPython.RunCpythonTestCliSpec (spec) where

import Data.List (sort)
import Paths_python_hs qualified
import PythonHS.TestSupport.WithExampleTimeout (withExampleTimeout)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, shouldBe, shouldContain)

spec :: Spec
spec = describe "run-cpython-test bulk CLI" $ do
  it "lists every case under third_party/cpython/Lib/test with --all" $ withExampleTimeout $ do
    withSampleRepo $ \root -> do
      exe <- runCpythonTestExecutablePath
      (code, out, _err) <-
        readCreateProcessWithExitCode (proc exe ["--repo-root", root, "--all", "--list"]) ""
      code `shouldBe` ExitSuccess
      sort (lines out)
        `shouldBe` sort
          [ okLine,
            badLine
          ]

  it "runs --all --bulk, exits successfully, and appends pass lines" $ withExampleTimeout $ do
    withSampleRepo $ \root -> do
      let passPath = root </> "pass.txt"
      exe <- runCpythonTestExecutablePath
      (code, out, _err) <-
        readCreateProcessWithExitCode
          (proc exe ["--repo-root", root, "--all", "--bulk", "--jobs", "2", "--out", passPath])
          ""
      code `shouldBe` ExitSuccess
      out `shouldContain` "bulk summary: 2 cases, 1 passed, 1 failed"
      contents <- readFile passPath
      contents `shouldBe` okLine ++ "\n"

  it "writes failure lines to the failures file with --failures-out" $ withExampleTimeout $ do
    withSampleRepo $ \root -> do
      let passPath = root </> "pass.txt"
          failuresPath = root </> "failures.txt"
      exe <- runCpythonTestExecutablePath
      (code, out, _err) <-
        readCreateProcessWithExitCode
          (proc exe ["--repo-root", root, "--all", "--bulk", "--jobs", "2", "--out", passPath, "--failures-out", failuresPath])
          ""
      code `shouldBe` ExitSuccess
      out `shouldContain` "bulk summary: 2 cases, 1 passed, 1 failed"
      failureLines <- fmap lines (readFile failuresPath)
      map (takeWhile (/= '\t')) failureLines `shouldBe` [badLine]
  where
    okLine = "third_party/cpython/Lib/test/test_sample.py::T::test_ok"
    badLine = "third_party/cpython/Lib/test/test_sample.py::T::test_bad"

    withSampleRepo action =
      withSystemTempDirectory "run-cpython-test-cli" $ \root -> do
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

    runCpythonTestExecutablePath = do
      binDir <- Paths_python_hs.getBinDir
      testExe <- getExecutablePath
      let baseDir = takeDirectory testExe
      let candidateDirs = take 12 (iterate takeDirectory baseDir)
      let candidatePaths =
            [binDir </> "run-cpython-test"]
              ++ map
                (</> "x/run-cpython-test/build/run-cpython-test/run-cpython-test")
                candidateDirs
      found <- findFirstExistingPath candidatePaths
      case found of
        Just path -> pure path
        Nothing -> error "run-cpython-test executable not found"

    findFirstExistingPath [] = pure Nothing
    findFirstExistingPath (candidate : rest) = do
      exists <- doesFileExist candidate
      if exists
        then pure (Just candidate)
        else findFirstExistingPath rest
