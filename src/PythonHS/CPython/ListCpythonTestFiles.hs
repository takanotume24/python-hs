module PythonHS.CPython.ListCpythonTestFiles (listCpythonTestFiles) where

import Data.List (isPrefixOf, sort)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeExtension, (</>))

-- | List every @test_*.py@ file under the repository's bundled CPython test
-- directory, relative to @repoRoot@, in sorted order.
listCpythonTestFiles :: FilePath -> IO [FilePath]
listCpythonTestFiles repoRoot = do
  directoryExists <- doesDirectoryExist (repoRoot </> testDirectoryPath)
  if not directoryExists
    then pure []
    else do
      entries <- listDirectory (repoRoot </> testDirectoryPath)
      pure (sort [testDirectoryPath </> entry | entry <- entries, isTestFile entry])
  where
    testDirectoryPath = "third_party/cpython/Lib/test"

    isTestFile entry =
      "test_" `isPrefixOf` entry && takeExtension entry == ".py"
