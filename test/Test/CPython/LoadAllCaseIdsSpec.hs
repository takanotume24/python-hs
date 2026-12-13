module Test.CPython.LoadAllCaseIdsSpec (spec) where

import Data.List (sort)
import PythonHS.CPython.CaseId (CaseId (..))
import PythonHS.CPython.LoadAllCaseIds (loadAllCaseIds)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "loadAllCaseIds" $ do
  it "collects every test method from every test file" $ do
    withSampleRepo $ \root -> do
      result <- loadAllCaseIds root
      fmap sort result
        `shouldBe` Right
          ( sort
              [ caseId "third_party/cpython/Lib/test/test_a.py" "FirstTest" "test_one",
                caseId "third_party/cpython/Lib/test/test_a.py" "FirstTest" "test_two",
                caseId "third_party/cpython/Lib/test/test_a.py" "SecondTest" "test_three",
                caseId "third_party/cpython/Lib/test/test_b.py" "OnlyTest" "test_four"
              ]
          )

  it "returns an empty list when the test directory is missing" $ do
    withSystemTempDirectory "load-all-case-ids" $ \root -> do
      result <- loadAllCaseIds root
      result `shouldBe` Right ([] :: [CaseId])
  where
    caseId file className methodName =
      CaseId
        { caseIdFile = file,
          caseIdClassName = className,
          caseIdMethodName = methodName
        }

    withSampleRepo action =
      withSystemTempDirectory "load-all-case-ids" $ \root -> do
        let testDirectory = root </> "third_party/cpython/Lib/test"
        createDirectoryIfMissing True testDirectory
        writeFile
          (testDirectory </> "test_a.py")
          ( unlines
              [ "class FirstTest:",
                "    def test_one(self):",
                "        pass",
                "    def test_two(self):",
                "        pass",
                "class SecondTest:",
                "    def test_three(self):",
                "        pass"
              ]
          )
        writeFile
          (testDirectory </> "test_b.py")
          ( unlines
              [ "class OnlyTest:",
                "    def test_four(self):",
                "        pass"
              ]
          )
        writeFile
          (testDirectory </> "notes.py")
          ( unlines
              [ "class Ignored:",
                "    def test_five(self):",
                "        pass"
              ]
          )
        writeFile
          (testDirectory </> "test_notes.txt")
          ( unlines
              [ "class AlsoIgnored:",
                "    def test_six(self):",
                "        pass"
              ]
          )
        action root
