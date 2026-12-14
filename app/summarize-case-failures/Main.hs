module Main (main) where

import PythonHS.CPython.FailureKindCount (FailureKindCount (..))
import PythonHS.CPython.FailureSummary (FailureSummary (..))
import PythonHS.CPython.SummarizeCaseFailures (summarizeCaseFailures)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hGetContents, hPutStrLn, stderr, stdin)

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> do
      hPutStrLn stderr ("summarize-case-failures: " ++ err)
      exitFailure
    Right inputPath -> do
      rawInput <- readInput inputPath
      let summary = summarizeCaseFailures (lines rawInput)
      putStr (formatSummary summary)
      hPutStrLn stderr ("summarize-case-failures: total=" ++ show (failureSummaryTotal summary))
  where
    parseArgs [] = Right Nothing
    parseArgs [path] = Right (Just path)
    parseArgs (unexpected : _) = Left ("unexpected argument: " ++ unexpected)

    readInput Nothing = hGetContents stdin
    readInput (Just path) = readFile path

    formatSummary summary =
      unlines
        ( ["total\t" ++ show (failureSummaryTotal summary)]
            ++ [ "category\t" ++ name ++ "\t" ++ show count
               | (name, count) <- failureSummaryCategoryCounts summary
               ]
            ++ [ "kind\t"
                   ++ failureKindCountCategory kindCount
                   ++ "\t"
                   ++ failureKindCountKind kindCount
                   ++ "\t"
                   ++ show (failureKindCountCount kindCount)
                   ++ "\t"
                   ++ failureKindCountSampleCase kindCount
               | kindCount <- failureSummaryKindCounts summary
               ]
        )
