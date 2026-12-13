module Test.CPython.RunChunksConcurrentlySpec (spec) where

import Control.Exception (ErrorCall, try)
import PythonHS.CPython.ChunkList (chunkList)
import PythonHS.CPython.RunChunksConcurrently (runChunksConcurrently)
import PythonHS.TestSupport.WithExampleTimeout (withExampleTimeout)
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "runChunksConcurrently" $ do
  it "returns results in chunk order" $ withExampleTimeout $ do
    results <- runChunksConcurrently (\value -> pure (value * 2)) [1, 2, 3 :: Int]
    results `shouldBe` [2, 4, 6]

  it "returns no results for no chunks" $ withExampleTimeout $ do
    results <- runChunksConcurrently pure ([] :: [Int])
    results `shouldBe` ([] :: [Int])

  it "preserves order across many chunks" $ withExampleTimeout $ do
    let items = [1 .. 10 :: Int]
    results <- runChunksConcurrently (pure . map (+ 100)) (chunkList 4 items)
    concat results `shouldBe` [101 .. 110]

  it "propagates a failure from any chunk" $ withExampleTimeout $ do
    outcome <-
      try (runChunksConcurrently (\_ -> error "boom") [1 :: Int]) ::
        IO (Either ErrorCall [()])
    case outcome of
      Left (_ :: ErrorCall) -> pure ()
      Right other -> expectationFailure ("expected an exception, got: " ++ show other)
