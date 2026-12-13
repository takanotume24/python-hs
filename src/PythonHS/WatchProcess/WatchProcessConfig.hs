module PythonHS.WatchProcess.WatchProcessConfig (WatchProcessConfig (..)) where

-- | Configuration for the watch-process monitor.
--
-- A value of @0@ disables a time-based feature (heartbeat, stall warning).
-- @watchProcessConfigStallKillSeconds@ is @Nothing@ when killing on stall
-- is disabled.
data WatchProcessConfig = WatchProcessConfig
  { watchProcessConfigPollSeconds :: Int,
    watchProcessConfigHeartbeatSeconds :: Int,
    watchProcessConfigStallWarnSeconds :: Int,
    watchProcessConfigStallKillSeconds :: Maybe Int,
    watchProcessConfigCommand :: [String]
  }
