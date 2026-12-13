module Test.VM.RunSourceVmStdlibGapsSpec (spec) where

import PythonHS.RunSourceVm (runSourceVm)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "runSourceVm stdlib parser gaps" $ do
  describe "tuple values" $ do
    it "unpacks a tuple value in assignment" $ do
      runSourceVm "a, b = 1, 2\nprint a + b\n" `shouldBe` Right ["3"]

    it "unpacks the result of a function returning a tuple" $ do
      runSourceVm "def f():\n    return 1, 2\nx, y = f()\nprint x * y\n" `shouldBe` Right ["2"]

    it "assigns a tuple value to a name" $ do
      runSourceVm "p = 1, 2\nprint p[0] + p[1]\n" `shouldBe` Right ["3"]

  describe "dotted assignment targets" $ do
    it "stores through a nested instance attribute" $ do
      runSourceVm
        "class Inner:\n    def __init__(self):\n        self.v = 1\nclass Outer:\n    def __init__(self):\n        self.inner = Inner()\no = Outer()\no.inner.v = 9\nprint o.inner.v\n"
        `shouldBe` Right ["9"]

  describe "keyword-only parameters" $ do
    it "applies the default for a keyword-only parameter" $ do
      runSourceVm "def f(a, *, b=1):\n    return a + b\nprint f(2)\n" `shouldBe` Right ["3"]

    it "accepts a keyword-only parameter by keyword" $ do
      runSourceVm "def f(a, *, b=1):\n    return a + b\nprint f(2, b=10)\n" `shouldBe` Right ["12"]

    it "accepts keyword-only params after *args" $ do
      runSourceVm "def f(*args, b=1):\n    return b\nprint f(1, 2, 3, b=7)\n" `shouldBe` Right ["7"]

  describe "list unpack targets" $ do
    it "unpacks a list literal into names" $ do
      runSourceVm "[a, b] = [1, 2]\nprint a - b\n" `shouldBe` Right ["-1"]

  describe "chained assignment" $ do
    it "assigns the same value to every target" $ do
      runSourceVm "x = y = 5\nprint x + y\n" `shouldBe` Right ["10"]

    it "evaluates the value only once" $ do
      runSourceVm "def f():\n    print 'called'\n    return 3\na = b = f()\nprint a + b\n" `shouldBe` Right ["called", "6"]

    it "supports chains inside a class body" $ do
      runSourceVm "class C:\n    A = B = 3\nprint C.A + C.B\n" `shouldBe` Right ["6"]

    it "supports chains in function locals" $ do
      runSourceVm "def f():\n    x = y = 2\n    return x + y\nprint f()\n" `shouldBe` Right ["4"]

  describe "attribute access on computed values" $ do
    it "reads a class attribute from a fresh instance" $ do
      runSourceVm "class A:\n    x = 5\nprint A().x\n" `shouldBe` Right ["5"]

    it "reads an instance attribute set in __init__" $ do
      runSourceVm "class A:\n    def __init__(self):\n        self.y = 3\nprint A().y\n" `shouldBe` Right ["3"]

    it "reads an attribute from a function result" $ do
      runSourceVm "class A:\n    x = 5\ndef getA():\n    return A()\nprint getA().x\n" `shouldBe` Right ["5"]

    it "chains attribute access through instances" $ do
      runSourceVm "class B:\n    v = 9\nclass A:\n    def __init__(self):\n        self.b = B()\nprint A().b.v\n" `shouldBe` Right ["9"]

    it "works inside f-strings" $ do
      runSourceVm "class A:\n    x = 5\nprint f\"v={A().x}\"\n" `shouldBe` Right ["v=5"]

    it "binds a method accessed on an instance" $ do
      runSourceVm "class A:\n    def get(self):\n        return 7\ng = A().get\nprint g()\n" `shouldBe` Right ["7"]

    it "raises an attribute error for a missing attribute" $ do
      runSourceVm "class A:\n    x = 5\nprint A().missing\n" `shouldBe` Left "Attribute error: undefined attribute missing at 3:10"

  describe "adjacent f-strings" $ do
    it "concatenates adjacent f-string literals" $ do
      runSourceVm "print f\"a{1 + 1}\" f\"b{2 + 2}\"\n" `shouldBe` Right ["a2b4"]

    it "concatenates adjacent f-strings with interpolation" $ do
      runSourceVm "x = 3\nprint f\"n={x}\" f\"!\"\n" `shouldBe` Right ["n=3!"]
