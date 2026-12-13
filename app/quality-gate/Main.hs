module Main (main) where

import Data.List (intercalate)
import PythonHS.QualityGate.GateWatchdogConfigFrom (gateWatchdogConfigFrom)
import PythonHS.WatchProcess.RunWatchedProcess (runWatchedProcess)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, stdout)
import System.Process (readProcessWithExitCode)

-- | Run every quality gate step under the watchdog so that a hung step is
-- warned about and killed automatically instead of stopping the whole gate.
--
-- Step output is streamed live. Silence is configurable through the
-- @QUALITY_GATE_*@ environment variables (see 'gateWatchdogConfigFrom').
main :: IO ()
main = do
  let gateSteps =
        [ ("cabal test", ["cabal", "test"]),
          ("check-structure", ["cabal", "run", "check-structure"]),
          ("ormolu", ["ormolu_check_placeholder"]),
          ("hlint", ["hlint", "--no-exit-code", "src", "app"]),
          ("detect-positional-args", ["cabal", "run", "detect-positional-args", "--", "src"])
        ]
  results <- mapM goGate gateSteps
  let failed = filter (not . snd) results
  putStrLn ""
  putStrLn "=== Quality Gate Summary ==="
  mapM_ (\(name, passed) -> putStrLn $ "  [" ++ (if passed then "PASS" else "FAIL") ++ "] " ++ name) results
  putStrLn ""
  if null failed
    then putStrLn "All quality gates passed!" >> exitWith ExitSuccess
    else putStrLn ("Failed: " ++ intercalate ", " (map fst failed)) >> exitWith (ExitFailure 1)
  where
    goGate (name, cmdArgs) = do
      putStrLn $ ">>> " ++ name
      hFlush stdout
      exitCode <- goCmd cmdArgs
      let passed = exitCode == ExitSuccess
      if passed
        then pure (name, True)
        else do
          putStrLn $ "  FAILED: " ++ name ++ " did not pass (output above)"
          pure (name, False)

    goCmd ("ormolu_check_placeholder" : _) = do
      (_, trackedFilesOutput, _) <- readProcessWithExitCode "git" ["ls-files", "*.hs"] ""
      let trackedFiles = filter (not . null) (lines trackedFilesOutput)
      if null trackedFiles
        then pure ExitSuccess
        else runWatchedStep ("ormolu" : "--mode" : "check" : trackedFiles)
    goCmd cmdArgs = runWatchedStep cmdArgs

    runWatchedStep cmdArgs = do
      config <- gateWatchdogConfigFrom lookupEnv cmdArgs
      runWatchedProcess config
