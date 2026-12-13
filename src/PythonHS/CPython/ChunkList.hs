module PythonHS.CPython.ChunkList (chunkList) where

-- | Split a list into at most @count@ consecutive chunks of nearly equal
-- size.
--
-- The chunk size is @ceil(length / count)@, so a job count larger than the
-- number of items yields one item per chunk. An empty input yields no
-- chunks; a job count of 1 or less yields a single chunk.
chunkList :: Int -> [a] -> [[a]]
chunkList count items
  | null items = []
  | count <= 1 = [items]
  | otherwise = splitIntoChunks chunkSize items
  where
    chunkSize = max 1 ((length items + count - 1) `div` count)

    splitIntoChunks _ [] = []
    splitIntoChunks size xs =
      let (chunk, rest) = splitAt size xs
       in chunk : splitIntoChunks size rest
