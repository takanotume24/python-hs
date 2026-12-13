module Test.CPython.HasSuspiciousSourceTextSpec (spec) where

import PythonHS.CPython.HasSuspiciousSourceText (hasSuspiciousSourceText)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "hasSuspiciousSourceText" $ do
  it "detects a bare module token" $
    hasSuspiciousSourceText "        import random\n" `shouldBe` True

  it "detects a module attribute access" $
    hasSuspiciousSourceText "        t = time.time()\n" `shouldBe` True

  it "detects a suspicious call" $
    hasSuspiciousSourceText "        handle = open('/tmp/x')\n" `shouldBe` True

  it "ignores attribute accesses after a dot" $
    hasSuspiciousSourceText "        value = obj.os\n" `shouldBe` False

  it "ignores substrings inside identifiers" $
    hasSuspiciousSourceText "        runtime = 1\n" `shouldBe` False

  it "ignores quoted strings" $
    hasSuspiciousSourceText "        name = 'random'\n" `shouldBe` False

  it "keeps plain deterministic code clean" $
    hasSuspiciousSourceText "        self.assertEqual(1 + 1, 2)\n" `shouldBe` False
