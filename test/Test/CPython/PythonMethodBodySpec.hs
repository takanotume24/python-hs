module Test.CPython.PythonMethodBodySpec (spec) where

import PythonHS.CPython.PythonMethodBody (pythonMethodBody)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "pythonMethodBody" $ do
  let calcSource =
        unlines
          [ "import unittest",
            "",
            "class Calc(unittest.TestCase):",
            "    def setUp(self):",
            "        self.x = 0",
            "",
            "    def test_add(self):",
            "        result = 1 + 1",
            "        self.assertEqual(result, 2)",
            "",
            "    def test_sub(self):",
            "        self.assertEqual(1 - 1, 0)",
            ""
          ]
      simpleSource = unlines ["class T:", "    def one(self):", "        a = 1"]

  it "extracts the body of a method inside its class" $
    pythonMethodBody calcSource "Calc" "test_add"
      `shouldBe` "        result = 1 + 1\n        self.assertEqual(result, 2)\n"

  it "stops the body at the next method definition" $
    pythonMethodBody (unlines ["class T:", "    def one(self):", "        a = 1", "    def two(self):", "        b = 2"]) "T" "one"
      `shouldBe` "        a = 1\n"

  it "returns an empty body for a missing method" $
    pythonMethodBody simpleSource "T" "missing" `shouldBe` ""

  it "returns an empty body for a missing class" $
    pythonMethodBody simpleSource "Missing" "one" `shouldBe` ""

  it "finds the target class even when another class comes first" $
    pythonMethodBody (unlines ["class A:", "    def one(self):", "        pass", "", "class B:", "    def two(self):", "        x = 1"]) "B" "two"
      `shouldBe` "        x = 1\n"
