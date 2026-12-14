module Test.VM.RunSourceVmSubscriptUnpackSpec (spec) where

import PythonHS.RunSourceVm (runSourceVm)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "runSourceVm subscript unpack assignment" $ do
  it "swaps two list elements through subscript targets" $ do
    runSourceVm "values = [1, 2]\ni, n = 0, 2\nvalues[i], values[n-i-1] = values[n-i-1], values[i]\nprint values\n"
      `shouldBe` Right ["[2, 1]"]

  it "assigns to a mix of a name and a subscript" $ do
    runSourceVm "values = [1, 2]\nfirst, values[0] = 7, 9\nprint first\nprint values\n"
      `shouldBe` Right ["7", "[9, 2]"]

  it "assigns to instance attributes and subscripts together" $ do
    runSourceVm "class Box:\n  def __init__(self):\n    self.value = 1\nbox = Box()\nvalues = [0, 2]\nbox.value, values[1] = 5, 6\nprint box.value\nprint values\n"
      `shouldBe` Right ["5", "[0, 6]"]
