module Test.CPython.ChunkListSpec (spec) where

import PythonHS.CPython.ChunkList (chunkList)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "chunkList" $ do
  it "splits into nearly equal consecutive chunks" $
    chunkList 3 [1 .. 7 :: Int] `shouldBe` [[1, 2, 3], [4, 5, 6], [7]]

  it "returns a single chunk when the job count is 1" $
    chunkList 1 [1, 2, 3 :: Int] `shouldBe` [[1, 2, 3]]

  it "treats zero or negative job counts as a single chunk" $
    chunkList 0 [1, 2 :: Int] `shouldBe` [[1, 2]]

  it "caps the chunk count at the number of items" $
    chunkList 8 [1 .. 5 :: Int] `shouldBe` [[1], [2], [3], [4], [5]]

  it "returns no chunks for an empty input" $
    chunkList 4 [] `shouldBe` ([] :: [[Int]])

  it "preserves the original order when concatenated" $
    concat (chunkList 4 [1 .. 10 :: Int]) `shouldBe` [1 .. 10 :: Int]
