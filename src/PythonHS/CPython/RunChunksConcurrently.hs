module PythonHS.CPython.RunChunksConcurrently (runChunksConcurrently) where

import Control.Concurrent (MVar, forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, throwIO, try)

-- | Run one action per chunk in a separate thread and collect the results
-- in chunk order.
--
-- Each chunk captures its own exceptions and hands them to the collector,
-- which re-throws the first failure. Propagation therefore does not depend
-- on linked-thread exception semantics and works on single-threaded RTSes
-- too. Actual parallelism requires a threaded runtime; without one the
-- chunks still run correctly, just interleaved on a single thread.
runChunksConcurrently :: (chunk -> IO b) -> [chunk] -> IO [b]
runChunksConcurrently runChunk chunks = do
  outcomeVars <- mapM (spawnChunk runChunk) chunks
  outcomes <- mapM takeMVar outcomeVars
  case sequence outcomes of
    Left err -> throwIO err
    Right results -> pure results
  where
    spawnChunk :: (chunk -> IO b) -> chunk -> IO (MVar (Either SomeException b))
    spawnChunk run chunk = do
      outcomeVar <- newEmptyMVar
      _ <- forkIO $ do
        outcome <- try @SomeException (run chunk)
        putMVar outcomeVar outcome
      pure outcomeVar
