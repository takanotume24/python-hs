module Test.VM.RunSourceVmBigIntSpec (spec) where

import PythonHS.RunSourceVm (runSourceVm)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "runSourceVm big integer arithmetic" $ do
  describe "exact arithmetic beyond 2^53" $ do
    it "subtracts without double rounding" $ do
      runSourceVm "print(999999999999999999 - 1)\n" `shouldBe` Right ["999999999999999998"]

    it "subtracts after a power" $ do
      runSourceVm "print(2**62 - 1)\n" `shouldBe` Right ["4611686018427387903"]

    it "multiplies without double rounding" $ do
      runSourceVm "print(999999999999999999 * 2)\n" `shouldBe` Right ["1999999999999999998"]

    it "floor divides exactly" $ do
      runSourceVm "print((10**18 + 1) // 3)\n" `shouldBe` Right ["333333333333333333"]

    it "compares exactly" $ do
      runSourceVm "print(2**62 > 2**62 - 1)\n" `shouldBe` Right ["1"]

    it "adds beyond the Int64 range exactly" $ do
      runSourceVm "print(9223372036854775807 + 1)\n" `shouldBe` Right ["9223372036854775808"]

  describe "huge shift counts" $ do
    it "shifts zero left by a count above the Int range" $ do
      runSourceVm "print(0 << 9223372036854775808)\n" `shouldBe` Right ["0"]

    it "shifts zero left by a huge computed count" $ do
      runSourceVm "print(0 << (1 << 1000))\n" `shouldBe` Right ["0"]

    it "shifts right by a huge count" $ do
      runSourceVm "print(42 >> (1 << 1000))\n" `shouldBe` Right ["0"]

    it "shifts a negative value right by a huge count" $ do
      runSourceVm "print((-42) >> (1 << 1000))\n" `shouldBe` Right ["-1"]

    it "shifts 2**128 right by a huge count" $ do
      runSourceVm "print(2**128 >> (1 << 1000))\n" `shouldBe` Right ["0"]

    it "raises a memory error for a huge left shift of a nonzero value" $ do
      runSourceVm "print(1 << (1 << 1000))\n" `shouldBe` Left "Memory error: shift count too large at 1:9"

    it "keeps rejecting negative shift counts" $ do
      runSourceVm "print(0 << -1)\n" `shouldBe` Left "Value error: negative shift count at 1:9"

    it "still shifts small counts exactly" $ do
      runSourceVm "print(1 << 100)\n" `shouldBe` Right ["1267650600228229401496703205376"]

    it "still floor shifts negative values exactly" $ do
      runSourceVm "print((-42) >> 3)\n" `shouldBe` Right ["-6"]
