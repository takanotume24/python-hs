module PythonHS.WatchProcess.Watchdog (watchdog) where

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.Time (NominalDiffTime, diffUTCTime, getCurrentTime, nominalDiffTimeToSeconds)
import PythonHS.WatchProcess.WatchProcessConfig (WatchProcessConfig (..))
import PythonHS.WatchProcess.WatchState (WatchState (..))
import System.IO (hFlush, hPutStrLn, stderr)
import System.Process (ProcessHandle, getProcessExitCode, terminateProcess)

-- | Poll the watched process until it exits.
--
-- On every poll tick: kill the process when the stall-kill threshold is
-- exceeded, otherwise emit a heartbeat when due and a one-shot stall
-- warning when the process has been silent long enough.
watchdog :: WatchProcessConfig -> ProcessHandle -> IORef WatchState -> IO ()
watchdog config processHandle stateVar = do
  threadDelay (pollSeconds * 1000000)
  exitCodeMaybe <- getProcessExitCode processHandle
  case exitCodeMaybe of
    Just _ -> pure ()
    Nothing -> do
      now <- getCurrentTime
      state <- readIORef stateVar
      let idleSeconds = diffToSeconds (diffUTCTime now (watchStateLastOutput state))
      if killDue idleSeconds
        then killStalledProcess idleSeconds
        else do
          emitHeartbeat now state
          emitStallWarning state idleSeconds
          watchdog config processHandle stateVar
  where
    pollSeconds = max 1 (watchProcessConfigPollSeconds config)
    heartbeatSeconds = watchProcessConfigHeartbeatSeconds config
    stallWarnSeconds = watchProcessConfigStallWarnSeconds config

    diffToSeconds :: NominalDiffTime -> Double
    diffToSeconds = realToFrac . nominalDiffTimeToSeconds

    killDue idleSeconds =
      maybe
        False
        (\killSeconds -> idleSeconds >= fromIntegral killSeconds)
        (watchProcessConfigStallKillSeconds config)

    killStalledProcess idleSeconds = do
      hPutStrLn
        stderr
        ("watch-process: killing command (no output for " ++ formatSeconds idleSeconds ++ ")")
      hFlush stderr
      terminateProcess processHandle

    emitHeartbeat now state =
      when (heartbeatSeconds > 0 && heartbeatDue now state) $ do
        let beatElapsed = diffToSeconds (diffUTCTime now (watchStateLastHeartbeat state))
        modifyIORef' stateVar (\current -> current {watchStateLastHeartbeat = now})
        hPutStrLn
          stderr
          ( "watch-process: heartbeat: silent for "
              ++ formatSeconds beatElapsed
              ++ ", lines captured: "
              ++ show (watchStateLineCount state)
          )
        hFlush stderr

    heartbeatDue now state =
      diffUTCTime now (watchStateLastHeartbeat state) >= fromIntegral heartbeatSeconds

    emitStallWarning state idleSeconds =
      when
        ( stallWarnSeconds > 0
            && not (watchStateWarned state)
            && idleSeconds >= fromIntegral stallWarnSeconds
        )
        $ do
          modifyIORef' stateVar (\current -> current {watchStateWarned = True})
          hPutStrLn
            stderr
            ("watch-process: warning: no output for " ++ formatSeconds idleSeconds)
          hFlush stderr

    formatSeconds seconds = show (round seconds :: Int) ++ "s"
