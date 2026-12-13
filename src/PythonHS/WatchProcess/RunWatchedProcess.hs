module PythonHS.WatchProcess.RunWatchedProcess (runWatchedProcess) where

import Control.Concurrent (forkIO)
import Control.Exception (IOException, displayException, try)
import Data.IORef (newIORef)
import Data.Time (getCurrentTime)
import PythonHS.WatchProcess.RecordWatchedLine (recordWatchedLine)
import PythonHS.WatchProcess.RelayStream (relayStream)
import PythonHS.WatchProcess.SpawnWatchedProcess (spawnWatchedProcess)
import PythonHS.WatchProcess.SpawnedProcess (SpawnedProcess (..))
import PythonHS.WatchProcess.WatchProcessConfig (WatchProcessConfig (..))
import PythonHS.WatchProcess.WatchState (WatchState (..))
import PythonHS.WatchProcess.Watchdog (watchdog)
import System.Exit (ExitCode (..))
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.Process (waitForProcess)

-- | Run the configured command under the watchdog and return its exit
-- code. Child output is relayed verbatim; a spawn failure is reported on
-- stderr and yields exit code 127.
runWatchedProcess :: WatchProcessConfig -> IO ExitCode
runWatchedProcess config = do
  spawnOutcome <- try @IOException (spawnWatchedProcess (watchProcessConfigCommand config))
  case spawnOutcome of
    Left err -> do
      hPutStrLn stderr ("watch-process: cannot run command: " ++ displayException err)
      hFlush stderr
      pure (ExitFailure 127)
    Right spawned -> do
      now <- getCurrentTime
      stateVar <- newIORef (initialWatchState now)
      _ <-
        forkIO $
          relayStream
            (spawnedProcessStdout spawned)
            (\line -> putStrLn line >> recordWatchedLine stateVar line)
      _ <-
        forkIO $
          relayStream
            (spawnedProcessStderr spawned)
            (\line -> hPutStrLn stderr line >> recordWatchedLine stateVar line)
      watchdog config (spawnedProcessHandle spawned) stateVar
      exitCode <- waitForProcess (spawnedProcessHandle spawned)
      hFlush stdout
      hPutStrLn stderr ("watchdog: command exited with code " ++ describeExitCode exitCode)
      hFlush stderr
      pure exitCode
  where
    initialWatchState now =
      WatchState
        { watchStateLastOutput = now,
          watchStateWarned = False,
          watchStateLineCount = 0,
          watchStateLastHeartbeat = now
        }

    describeExitCode ExitSuccess = "0"
    describeExitCode (ExitFailure code) = show code
