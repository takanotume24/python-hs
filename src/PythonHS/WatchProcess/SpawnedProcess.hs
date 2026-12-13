module PythonHS.WatchProcess.SpawnedProcess (SpawnedProcess (..)) where

import System.IO (Handle)
import System.Process (ProcessHandle)

-- | A spawned child process together with its captured output handles.
data SpawnedProcess = SpawnedProcess
  { spawnedProcessHandle :: ProcessHandle,
    spawnedProcessStdout :: Handle,
    spawnedProcessStderr :: Handle
  }
