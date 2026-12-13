module PythonHS.WatchProcess.RelayStream (relayStream) where

import Control.Exception (IOException, try)
import System.IO (Handle, hGetLine)

-- | Copy lines from a handle into a sink until end of input.
--
-- Any read error (including EOF) ends the relay quietly; the watchdog
-- detects process exit through the process handle, not through this loop.
relayStream :: Handle -> (String -> IO ()) -> IO ()
relayStream handle sink = do
  outcome <- try (hGetLine handle) :: IO (Either IOException String)
  case outcome of
    Right line -> do
      sink line
      relayStream handle sink
    Left _err -> pure ()
