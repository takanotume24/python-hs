module Main (main) where

import Control.Monad (unless)
import Data.Maybe (isJust, isNothing)
import GHC.Conc (getNumCapabilities)
import PythonHS.CPython.AllCasesPassed (allCasesPassed)
import PythonHS.CPython.BulkRunConfig (BulkRunConfig (..))
import PythonHS.CPython.CaseReport (CaseReport (..))
import PythonHS.CPython.FailureCategorySummaryLines (failureCategorySummaryLines)
import PythonHS.CPython.FormatCaseId (formatCaseId)
import PythonHS.CPython.LoadAllCaseIds (loadAllCaseIds)
import PythonHS.CPython.LoadCaseIds (loadCaseIds)
import PythonHS.CPython.ReportJson (reportJson)
import PythonHS.CPython.ReportLines (reportLines)
import PythonHS.CPython.RunCaseIds (runCaseIds)
import PythonHS.CPython.RunCpythonTestBulk (runCpythonTestBulk)
import PythonHS.CPython.RunCpythonTestConfig (RunCpythonTestConfig (..))
import PythonHS.CPython.RunCpythonTestOptions (RunCpythonTestOptions (..))
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Left err -> do
      hPutStrLn stderr err
      exitFailure
    Right options -> do
      caseIdsResult <- loadCaseIdSource options
      case caseIdsResult of
        Left err -> do
          hPutStrLn stderr ("run-cpython-test: " ++ err)
          exitFailure
        Right caseIds
          | runCpythonTestOptionsList options -> mapM_ (putStrLn . formatCaseId) caseIds
          | runCpythonTestOptionsBulk options -> runBulkMode options caseIds
          | otherwise -> runSingleMode options caseIds
  where
    loadCaseIdSource options =
      let config = runCpythonTestOptionsConfig options
       in if runCpythonTestOptionsAll options
            then loadAllCaseIds (runCpythonTestConfigRepoRoot config)
            else
              loadCaseIds
                (runCpythonTestConfigRepoRoot config)
                (runCpythonTestConfigAllowlistPath config)

    runBulkMode options caseIds = do
      let config = runCpythonTestOptionsConfig options
      jobs <- maybe getNumCapabilities pure (runCpythonTestOptionsJobs options)
      let bulkConfig =
            BulkRunConfig
              { bulkRunConfigBase = config,
                bulkRunConfigJobs = jobs,
                bulkRunConfigPassFilePath = runCpythonTestOptionsPassOutPath options,
                bulkRunConfigFailuresOutPath = runCpythonTestOptionsFailuresOutPath options
              }
      reports <- runCpythonTestBulk bulkConfig caseIds
      printBulkSummary jobs reports
      case runCpythonTestOptionsPassOutPath options of
        Just passFilePath -> putStrLn ("pass lines appended to " ++ passFilePath)
        Nothing -> pure ()
      case runCpythonTestOptionsFailuresOutPath options of
        Just failuresFilePath -> putStrLn ("failure lines appended to " ++ failuresFilePath)
        Nothing -> pure ()

    printBulkSummary jobs reports = do
      let passedCount = length (filter (isNothing . caseReportFailure) reports)
          failedCount = length reports - passedCount
      putStrLn
        ( "bulk summary: "
            ++ show (length reports)
            ++ " cases, "
            ++ show passedCount
            ++ " passed, "
            ++ show failedCount
            ++ " failed, "
            ++ show jobs
            ++ " jobs"
        )
      mapM_ putStrLn (failureCategorySummaryLines reports)

    runSingleMode options caseIds = do
      reports <- runCaseIds (runCpythonTestOptionsConfig options) caseIds
      if runCpythonTestOptionsJson options
        then putStr (reportJson reports)
        else do
          mapM_ putStrLn (reportLines reports)
          mapM_ putStrLn (failureCategorySummaryLines reports)
          let failedCount = length (filter (isJust . caseReportFailure) reports)
          putStrLn ("summary: " ++ show (length reports) ++ " cases, " ++ show failedCount ++ " failed")
      unless (allCasesPassed reports) exitFailure

    parseArgs = go initialOptions
      where
        initialOptions =
          RunCpythonTestOptions
            { runCpythonTestOptionsConfig =
                RunCpythonTestConfig
                  { runCpythonTestConfigRepoRoot = ".",
                    runCpythonTestConfigAllowlistPath = "cpython-tests.allowlist",
                    runCpythonTestConfigFileMode = False
                  },
              runCpythonTestOptionsJson = False,
              runCpythonTestOptionsList = False,
              runCpythonTestOptionsBulk = False,
              runCpythonTestOptionsAll = False,
              runCpythonTestOptionsJobs = Nothing,
              runCpythonTestOptionsPassOutPath = Nothing,
              runCpythonTestOptionsFailuresOutPath = Nothing
            }

        go options [] = Right options
        go options ("--json" : rest) =
          go options {runCpythonTestOptionsJson = True} rest
        go options ("--list" : rest) =
          go options {runCpythonTestOptionsList = True} rest
        go options ("--bulk" : rest) =
          go options {runCpythonTestOptionsBulk = True} rest
        go options ("--all" : rest) =
          go options {runCpythonTestOptionsAll = True} rest
        go options ("--file" : rest) =
          go
            options
              { runCpythonTestOptionsConfig =
                  (runCpythonTestOptionsConfig options) {runCpythonTestConfigFileMode = True}
              }
            rest
        go options ("--repo-root" : value : rest) =
          go
            options
              { runCpythonTestOptionsConfig =
                  (runCpythonTestOptionsConfig options) {runCpythonTestConfigRepoRoot = value}
              }
            rest
        go options ("--allowlist" : value : rest) =
          go
            options
              { runCpythonTestOptionsConfig =
                  (runCpythonTestOptionsConfig options) {runCpythonTestConfigAllowlistPath = value}
              }
            rest
        go options ("--jobs" : value : rest) =
          case reads value of
            [(jobs, "")]
              | jobs > 0 -> go options {runCpythonTestOptionsJobs = Just jobs} rest
            _ -> Left ("invalid --jobs value: " ++ value)
        go options ("--out" : value : rest) =
          go options {runCpythonTestOptionsPassOutPath = Just value} rest
        go options ("--failures-out" : value : rest) =
          go options {runCpythonTestOptionsFailuresOutPath = Just value} rest
        go _ (unknown : _) = Left ("unknown argument: " ++ unknown)
