module PythonHS.WatchProcess.ParseWatchProcessArgs (parseWatchProcessArgs) where

import PythonHS.WatchProcess.WatchProcessConfig (WatchProcessConfig (..))

-- | Parse @watch-process@ command-line arguments.
--
-- Everything after @--@ is the command to watch. Defaults: poll every
-- second, heartbeat every 60 seconds, stall warning after 300 seconds of
-- silence, no stall kill. A value of @0@ disables a time-based feature.
parseWatchProcessArgs :: [String] -> Either String WatchProcessConfig
parseWatchProcessArgs args = do
  (optionArgs, commandArgs) <- splitOptionAndCommandArgs args
  config <- applyOptions initialConfig optionArgs
  if null commandArgs
    then Left "missing command (use: watch-process [options] -- <command> [args...])"
    else Right config {watchProcessConfigCommand = commandArgs}
  where
    initialConfig =
      WatchProcessConfig
        { watchProcessConfigPollSeconds = 1,
          watchProcessConfigHeartbeatSeconds = 60,
          watchProcessConfigStallWarnSeconds = 300,
          watchProcessConfigStallKillSeconds = Nothing,
          watchProcessConfigCommand = []
        }

    splitOptionAndCommandArgs arguments =
      let (beforeSeparator, afterSeparator) = break (== "--") arguments
       in case afterSeparator of
            [] -> Right (beforeSeparator, [])
            (_ : commandArgs) -> Right (beforeSeparator, commandArgs)

    applyOptions config [] = Right config
    applyOptions _config (option : []) = Left ("missing value for " ++ option)
    applyOptions config (option : value : rest) =
      case option of
        "--poll" ->
          applySeconds config "poll" value $ \seconds ->
            applyOptions config {watchProcessConfigPollSeconds = seconds} rest
        "--heartbeat" ->
          applySeconds config "heartbeat" value $ \seconds ->
            applyOptions config {watchProcessConfigHeartbeatSeconds = seconds} rest
        "--stall-warn" ->
          applySeconds config "stall-warn" value $ \seconds ->
            applyOptions config {watchProcessConfigStallWarnSeconds = seconds} rest
        "--stall-kill" ->
          applySeconds config "stall-kill" value $ \seconds ->
            applyOptions
              config
                { watchProcessConfigStallKillSeconds =
                    if seconds <= 0 then Nothing else Just seconds
                }
              rest
        _ -> Left ("unknown argument: " ++ option)

    applySeconds _config label value configure =
      case reads value of
        [(seconds, "")]
          | seconds >= 0 -> configure seconds
        _ -> Left ("invalid --" ++ label ++ " value: " ++ value)
