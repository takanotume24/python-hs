module Test.Tools.WatchProcessSpec (spec) where

import Paths_python_hs qualified
import PythonHS.TestSupport.WithExampleTimeout (withExampleTimeout)
import System.Directory (doesFileExist)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Process (proc, readCreateProcessWithExitCode)
import Test.Hspec (Spec, describe, it, shouldBe, shouldContain, shouldSatisfy)

spec :: Spec
spec = describe "watch-process" $ do
  it "streams command output and reports a zero exit code" $ withExampleTimeout $ do
    exe <- watchProcessExecutablePath
    (code, out, err) <-
      readCreateProcessWithExitCode
        (proc exe ["--poll", "1", "--heartbeat", "0", "--stall-warn", "60", "--", "sh", "-c", "echo hello"])
        ""
    code `shouldBe` ExitSuccess
    out `shouldContain` "hello"
    err `shouldContain` "watchdog: command exited with code 0"

  it "passes through a failing exit code" $ withExampleTimeout $ do
    exe <- watchProcessExecutablePath
    (code, _out, _err) <-
      readCreateProcessWithExitCode
        (proc exe ["--", "sh", "-c", "exit 3"])
        ""
    code `shouldBe` ExitFailure 3

  it "warns when the command produces no output" $ withExampleTimeout $ do
    exe <- watchProcessExecutablePath
    (_code, _out, err) <-
      readCreateProcessWithExitCode
        (proc exe ["--poll", "1", "--stall-warn", "1", "--heartbeat", "0", "--", "sh", "-c", "echo start; sleep 3"])
        ""
    err `shouldContain` "warning: no output"

  it "kills the command when the stall timeout is exceeded" $ withExampleTimeout $ do
    exe <- watchProcessExecutablePath
    (code, _out, err) <-
      readCreateProcessWithExitCode
        (proc exe ["--poll", "1", "--stall-kill", "2", "--heartbeat", "0", "--", "sleep", "30"])
        ""
    code `shouldSatisfy` (/= ExitSuccess)
    err `shouldContain` "killing command"

  it "prints heartbeat lines while the command runs" $ withExampleTimeout $ do
    exe <- watchProcessExecutablePath
    (_code, _out, err) <-
      readCreateProcessWithExitCode
        (proc exe ["--poll", "1", "--heartbeat", "1", "--stall-warn", "60", "--", "sleep", "3"])
        ""
    err `shouldContain` "heartbeat"

  it "reports a spawn failure for a missing command" $ withExampleTimeout $ do
    exe <- watchProcessExecutablePath
    (code, _out, err) <-
      readCreateProcessWithExitCode
        (proc exe ["--", "definitely-not-a-real-command-xyz"])
        ""
    (code == ExitSuccess) `shouldBe` False
    err `shouldContain` "watch-process:"
  where
    watchProcessExecutablePath = do
      binDir <- Paths_python_hs.getBinDir
      testExe <- getExecutablePath
      let baseDir = takeDirectory testExe
      let candidateDirs = take 12 (iterate takeDirectory baseDir)
      let candidatePaths =
            [binDir </> "watch-process"]
              ++ map (\dir -> dir </> "x/watch-process/build/watch-process/watch-process") candidateDirs
      found <- findFirstExistingPath candidatePaths
      case found of
        Just path -> pure path
        Nothing -> error "watch-process executable not found"

    findFirstExistingPath [] = pure Nothing
    findFirstExistingPath (candidate : rest) = do
      exists <- doesFileExist candidate
      if exists
        then pure (Just candidate)
        else findFirstExistingPath rest
