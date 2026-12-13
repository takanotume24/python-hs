module PythonHS.QualityGate.GateWatchdogConfigFrom (gateWatchdogConfigFrom) where

import PythonHS.WatchProcess.WatchProcessConfig (WatchProcessConfig (..))

-- | Build a watchdog configuration for one quality-gate step.
--
-- Every gate step runs under the watchdog: its output is streamed live, a
-- one-shot warning is emitted when the step is silent for too long, and the
-- step is killed automatically once the silence exceeds the stall-kill
-- threshold (so a hung step cannot stop the whole gate).
--
-- The thresholds are read from the environment and can be overridden with:
-- @QUALITY_GATE_POLL_SECONDS@, @QUALITY_GATE_HEARTBEAT_SECONDS@,
-- @QUALITY_GATE_STALL_WARN_SECONDS@, @QUALITY_GATE_STALL_KILL_SECONDS@.
-- Invalid or negative values fall back to the defaults. A stall-kill value
-- of @0@ disables automatic killing.
gateWatchdogConfigFrom :: (String -> IO (Maybe String)) -> [String] -> IO WatchProcessConfig
gateWatchdogConfigFrom lookupEnv command = do
  pollSeconds <- readSecondsOr lookupEnv "QUALITY_GATE_POLL_SECONDS" defaultPollSeconds
  heartbeatSeconds <-
    readSecondsOr lookupEnv "QUALITY_GATE_HEARTBEAT_SECONDS" defaultHeartbeatSeconds
  stallWarnSeconds <-
    readSecondsOr lookupEnv "QUALITY_GATE_STALL_WARN_SECONDS" defaultStallWarnSeconds
  stallKillSeconds <- readStallKillOr lookupEnv
  pure
    WatchProcessConfig
      { watchProcessConfigPollSeconds = pollSeconds,
        watchProcessConfigHeartbeatSeconds = heartbeatSeconds,
        watchProcessConfigStallWarnSeconds = stallWarnSeconds,
        watchProcessConfigStallKillSeconds = stallKillSeconds,
        watchProcessConfigCommand = command
      }
  where
    defaultPollSeconds = 1
    defaultHeartbeatSeconds = 0
    defaultStallWarnSeconds = 120
    defaultStallKillSeconds = Just 900

    readSecondsOr reader name fallback = do
      rawValue <- reader name
      pure $
        case rawValue of
          Just raw
            | [(seconds, "")] <- reads raw,
              (seconds :: Int) >= 0 ->
                seconds
          _ -> fallback

    readStallKillOr reader = do
      rawValue <- reader "QUALITY_GATE_STALL_KILL_SECONDS"
      let parsedSeconds =
            case rawValue of
              Just raw ->
                case reads raw of
                  [(seconds, "")] -> Just (seconds :: Int)
                  _ -> Nothing
              Nothing -> Nothing
      pure $
        case parsedSeconds of
          Just seconds
            | seconds > 0 -> Just seconds
            | seconds == 0 -> Nothing
          _ -> defaultStallKillSeconds
