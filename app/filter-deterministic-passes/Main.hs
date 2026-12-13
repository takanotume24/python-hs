module Main (main) where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing)
import PythonHS.CPython.CaseId (CaseId (..))
import PythonHS.CPython.FilterDeterministicPasses (filterDeterministicPasses)
import PythonHS.CPython.FilterPassesArgs (FilterPassesArgs (..))
import PythonHS.CPython.ParseCaseId (parseCaseId)
import PythonHS.CPython.ReadFileSafely (readFileSafely)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hGetContents, hPutStrLn, stderr, stdin)

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> do
      hPutStrLn stderr ("filter-deterministic-passes: " ++ err)
      exitFailure
    Right parsedArgs -> runFilterPasses parsedArgs
  where
    runFilterPasses parsedArgs = do
      rawInput <- readInput (filterPassesArgsInputPath parsedArgs)
      let caseLines = lines rawInput
          parsedCases = [caseId | Right caseId <- map parseCaseId caseLines]
          sourcePaths = nub (map caseIdFile parsedCases)
      sourceContents <- loadSources (filterPassesArgsRepoRoot parsedArgs) sourcePaths
      let (keptCases, excludedCases) =
            filterDeterministicPasses (\path -> Map.lookup path sourceContents) caseLines
      mapM_ putStrLn keptCases
      hPutStrLn
        stderr
        ( "filter-deterministic-passes: kept="
            ++ show (length keptCases)
            ++ ", excluded="
            ++ show (length excludedCases)
        )

    parseArgs = go initialArgs
      where
        initialArgs =
          FilterPassesArgs
            { filterPassesArgsRepoRoot = ".",
              filterPassesArgsInputPath = Nothing
            }
        go parsedArgs [] = Right parsedArgs
        go parsedArgs ("--repo-root" : value : rest) =
          go parsedArgs {filterPassesArgsRepoRoot = value} rest
        go parsedArgs (path : rest)
          | isNothing (filterPassesArgsInputPath parsedArgs) =
              go parsedArgs {filterPassesArgsInputPath = Just path} rest
        go _ (unexpected : _) =
          Left ("unexpected argument: " ++ unexpected)

    readInput Nothing = hGetContents stdin
    readInput (Just path) = readFile path

    loadSources repoRoot paths = do
      results <- mapM (loadSource repoRoot) paths
      pure (Map.fromList [sourceEntry | Right sourceEntry <- results])
      where
        loadSource sourceRoot path =
          fmap toSourceEntry (readFileSafely (sourceRoot </> path))
          where
            toSourceEntry (Right content) = Right (path, content)
            toSourceEntry (Left _) = Left ("unreadable source: " ++ path)
