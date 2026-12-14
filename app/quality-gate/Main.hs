module Main (main) where

import Control.Concurrent.Async (mapConcurrently)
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
-- The project is built once (with tests enabled) before the parallel phase.
-- The linter binaries are resolved once and then executed directly, so that
-- the only @cabal@ process during the parallel phase is @cabal test all@.
-- Concurrent @cabal@ invocations would otherwise race on the package database
-- inside @dist-newstyle@ while it is being reconfigured.
--
-- Step output is streamed live. Silence is configurable through the
-- @QUALITY_GATE_*@ environment variables (see 'gateWatchdogConfigFrom').
main :: IO ()
main = do
  buildResult <- goGate ("cabal build all", ["cabal", "build", "all", "--enable-tests"])
  checkStructureBin <- gateBinary "check-structure"
  detectPositionalArgsBin <- gateBinary "detect-positional-args"
  let gateSteps =
        [ ("cabal test all", ["cabal", "test", "all", "--enable-tests"]),
          ("check-structure", [checkStructureBin]),
          ("ormolu", ["ormolu_check_placeholder"]),
          ("hlint", ["hlint", "-j", "--no-exit-code", "src", "app"]),
          ("detect-positional-args", [detectPositionalArgsBin, "src"])
        ]
  results <- mapConcurrently goGate gateSteps
  let allResults = buildResult : results
      failed = filter (not . snd) allResults
  putStrLn ""
  putStrLn "=== Quality Gate Summary ==="
  mapM_ (\(name, passed) -> putStrLn $ "  [" ++ (if passed then "PASS" else "FAIL") ++ "] " ++ name) allResults
  putStrLn ""
  if null failed
    then putStrLn "All quality gates passed!" >> exitWith ExitSuccess
    else putStrLn ("Failed: " ++ intercalate ", " (map fst failed)) >> exitWith (ExitFailure 1)
  where
    gateBinary name = do
      (exitCode, output, errorOutput) <- readProcessWithExitCode "cabal" ["list-bin", name] ""
      case (exitCode, filter (not . null) (lines output)) of
        (ExitSuccess, binPath : _) -> pure binPath
        _ -> do
          putStrLn ("Failed to locate " ++ name ++ ": " ++ errorOutput)
          exitWith (ExitFailure 1)

    goGate (name, cmdArgs) = do
      putStrLn $ ">>> " ++ name
      hFlush stdout
      exitCode <- goCmd cmdArgs
      let passed = exitCode == ExitSuccess
      putStrLn ("  [" ++ (if passed then "PASS" else "FAIL") ++ "] " ++ name)
      hFlush stdout
      pure (name, passed)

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
