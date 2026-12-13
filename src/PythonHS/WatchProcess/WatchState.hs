module PythonHS.WatchProcess.WatchState (WatchState (..)) where

import Data.Time (UTCTime)

-- | Mutable state shared between the output relays and the watchdog.
data WatchState = WatchState
  { watchStateLastOutput :: UTCTime,
    watchStateWarned :: Bool,
    watchStateLineCount :: Int,
    watchStateLastHeartbeat :: UTCTime
  }
