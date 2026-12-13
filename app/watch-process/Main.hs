module Main (main) where

import PythonHS.WatchProcess.ParseWatchProcessArgs (parseWatchProcessArgs)
import PythonHS.WatchProcess.RunWatchedProcess (runWatchedProcess)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStrLn, stderr)

-- | Entry point for @watch-process@: a watchdog for long-running commands.
--
-- Usage: @watch-process [--poll N] [--heartbeat N] [--stall-warn N]
-- [--stall-kill N] -- <command> [args...]@
main :: IO ()
main = do
  args <- getArgs
  case parseWatchProcessArgs args of
    Left err -> do
      hPutStrLn stderr ("watch-process: " ++ err)
      exitWith (ExitFailure 2)
    Right config -> do
      exitCode <- runWatchedProcess config
      exitWith exitCode
