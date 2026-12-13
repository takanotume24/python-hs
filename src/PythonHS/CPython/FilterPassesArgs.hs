module PythonHS.CPython.FilterPassesArgs (FilterPassesArgs (..)) where

-- | Command-line arguments for the deterministic PASS filter: the repository
-- root that test case paths are resolved against, and the optional input file
-- of bulk-run PASS lines (standard input is used when it is absent).
data FilterPassesArgs = FilterPassesArgs
  { filterPassesArgsRepoRoot :: FilePath,
    filterPassesArgsInputPath :: Maybe FilePath
  }
