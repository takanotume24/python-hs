module PythonHS.WatchProcess.RecordWatchedLine (recordWatchedLine) where

import Data.IORef (IORef, modifyIORef')
import Data.Time (getCurrentTime)
import PythonHS.WatchProcess.WatchState (WatchState (..))

-- | Note that one line of child output arrived: reset the stall clock and
-- the warn-once flag, and count the line.
recordWatchedLine :: IORef WatchState -> String -> IO ()
recordWatchedLine stateVar _line = do
  now <- getCurrentTime
  modifyIORef'
    stateVar
    ( \state ->
        state
          { watchStateLastOutput = now,
            watchStateWarned = False,
            watchStateLineCount = watchStateLineCount state + 1
          }
    )
