module Test.CPython.FilterDeterministicPassesSpec (spec) where

import Data.Map.Strict qualified as Map
import PythonHS.CPython.FilterDeterministicPasses (filterDeterministicPasses)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "filterDeterministicPasses" $ do
  let files =
        Map.fromList
          [ ("test_clean.py", "import unittest\n\nclass T(unittest.TestCase):\n    def test_ok(self):\n        self.assertEqual(1, 1)\n\n    def test_bad(self):\n        import random\n"),
            ("test_random.py", "import unittest\nimport random\n\nclass T(unittest.TestCase):\n    def test_rng(self):\n        random.seed(1)\n")
          ]
      lookupFile path = Map.lookup path files

  it "keeps deterministic cases and excludes nondeterministic ones" $
    filterDeterministicPasses
      lookupFile
      [ "test_clean.py::T::test_ok",
        "test_clean.py::T::test_bad",
        "test_random.py::T::test_rng"
      ]
      `shouldBe` ( ["test_clean.py::T::test_ok"],
                   ["test_clean.py::T::test_bad", "test_random.py::T::test_rng"]
                 )

  it "deduplicates repeated case lines" $
    filterDeterministicPasses lookupFile ["test_clean.py::T::test_ok", "test_clean.py::T::test_ok"]
      `shouldBe` (["test_clean.py::T::test_ok"], [])

  it "excludes cases whose source file cannot be read" $
    filterDeterministicPasses lookupFile ["test_missing.py::T::test_ok"]
      `shouldBe` ([], ["test_missing.py::T::test_ok"])

  it "skips lines that are not case identifiers" $
    filterDeterministicPasses lookupFile ["not a case line", ""]
      `shouldBe` ([], [])
