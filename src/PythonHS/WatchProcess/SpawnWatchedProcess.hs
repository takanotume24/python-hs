module PythonHS.WatchProcess.SpawnWatchedProcess (spawnWatchedProcess) where

import PythonHS.WatchProcess.SpawnedProcess (SpawnedProcess (..))
import System.Process (CreateProcess (..), StdStream (CreatePipe), createProcess, proc)

-- | Spawn a child process with piped stdout and stderr.
spawnWatchedProcess :: [String] -> IO SpawnedProcess
spawnWatchedProcess (program : programArgs) = do
  -- createProcess returns (mb_stdin_hdl, mb_stdout_hdl, mb_stderr_hdl, ph).
  (_, maybeStdout, maybeStderr, processHandle) <-
    createProcess
      ( (proc program programArgs)
          { std_out = CreatePipe,
            std_err = CreatePipe
          }
      )
  case (maybeStdout, maybeStderr) of
    (Just stdoutHandle, Just stderrHandle) ->
      pure
        SpawnedProcess
          { spawnedProcessHandle = processHandle,
            spawnedProcessStdout = stdoutHandle,
            spawnedProcessStderr = stderrHandle
          }
    _ -> error "watch-process: failed to create output pipes"
spawnWatchedProcess [] = error "watch-process: empty command"
