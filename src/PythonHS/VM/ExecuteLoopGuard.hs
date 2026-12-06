module PythonHS.VM.ExecuteLoopGuard (executeLoopGuard) where

import Data.Map.Strict qualified as Map
import PythonHS.VM.ExecuteLoopGuardConfig (ExecuteLoopGuardConfig (..))
import PythonHS.VM.LoopState (LoopState (..))
import PythonHS.VM.VMState (VMState (..))

-- | Track loop re-entry counts while advancing the instruction pointer.
--
-- The former 2000-iteration limit was removed so that long-running CPython
-- test loops can complete; the counter is still maintained because the loop
-- state is reset per call and kept for debugging purposes.
executeLoopGuard :: ExecuteLoopGuardConfig -> Either String VMState
executeLoopGuard config =
  let state = executeLoopGuardState config
      currentCount = Map.findWithDefault 0 (vmIp state) (loopCounts (vmLoop state))
   in Right
        state
          { vmIp = vmIp state + 1,
            vmLoop = (vmLoop state) {loopCounts = Map.insert (vmIp state) (currentCount + 1) (loopCounts (vmLoop state))}
          }
