module PythonHS.TestSupport.WithExampleTimeout (withExampleTimeout) where

import Control.Concurrent (forkIO, isEmptyMVar, myThreadId, newEmptyMVar, putMVar, takeMVar, threadDelay, throwTo)
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (unless)
import PythonHS.TestSupport.ExampleTimeoutError (ExampleTimeoutError (..))
import System.Environment (lookupEnv)

-- | Run an example action under a timeout so that a single hung test cannot
-- stop the whole suite.
--
-- On timeout the example fails with 'ExampleTimeoutError'. The hung action
-- keeps running in the background; it can no longer block other examples.
-- The timeout in seconds is read from the @PYTHON_HS_TEST_TIMEOUT@
-- environment variable; the default is 30 seconds.
--
-- Only base is used: the action runs in a forked thread whose outcome is
-- reported through an MVar, and a watchdog thread interrupts the waiting
-- example thread once the deadline passes.
withExampleTimeout :: IO a -> IO a
withExampleTimeout action = do
  timeoutSeconds <- resolveTimeoutSeconds
  runnerThreadId <- myThreadId
  resultVar <- newEmptyMVar
  doneVar <- newEmptyMVar
  _ <- forkIO $ do
    outcome <- try @SomeException action
    putMVar doneVar ()
    putMVar resultVar outcome
  _ <- forkIO $ do
    threadDelay (timeoutSeconds * 1000000)
    finished <- isEmptyMVar doneVar
    unless finished $ throwTo runnerThreadId (ExampleTimeoutError timeoutSeconds)
  outcome <- takeMVar resultVar
  either throwIO pure outcome
  where
    resolveTimeoutSeconds = do
      envValue <- lookupEnv "PYTHON_HS_TEST_TIMEOUT"
      pure $
        case envValue of
          Just rawValue
            | [(seconds, "")] <- reads rawValue,
              (seconds :: Int) > 0 ->
                seconds
          _ -> defaultTimeoutSeconds

    defaultTimeoutSeconds = 30
