module Test.QualityGate.GateWatchdogConfigSpec (spec) where

import PythonHS.QualityGate.GateWatchdogConfigFrom (gateWatchdogConfigFrom)
import PythonHS.WatchProcess.WatchProcessConfig (WatchProcessConfig (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "gateWatchdogConfigFrom" $ do
  it "uses default thresholds when the environment is empty" $ do
    config <- gateWatchdogConfigFrom (fakeLookup []) ["cabal", "test"]
    watchProcessConfigPollSeconds config `shouldBe` 1
    watchProcessConfigHeartbeatSeconds config `shouldBe` 0
    watchProcessConfigStallWarnSeconds config `shouldBe` 120
    watchProcessConfigStallKillSeconds config `shouldBe` Just 900
    watchProcessConfigCommand config `shouldBe` ["cabal", "test"]

  it "overrides the thresholds from the environment" $ do
    let entries =
          [ ("QUALITY_GATE_POLL_SECONDS", "2"),
            ("QUALITY_GATE_HEARTBEAT_SECONDS", "30"),
            ("QUALITY_GATE_STALL_WARN_SECONDS", "60"),
            ("QUALITY_GATE_STALL_KILL_SECONDS", "300")
          ]
    config <- gateWatchdogConfigFrom (fakeLookup entries) ["sh", "-c", "true"]
    watchProcessConfigPollSeconds config `shouldBe` 2
    watchProcessConfigHeartbeatSeconds config `shouldBe` 30
    watchProcessConfigStallWarnSeconds config `shouldBe` 60
    watchProcessConfigStallKillSeconds config `shouldBe` Just 300

  it "disables stall killing when the kill seconds are zero" $ do
    let entries = [("QUALITY_GATE_STALL_KILL_SECONDS", "0")]
    config <- gateWatchdogConfigFrom (fakeLookup entries) ["true"]
    watchProcessConfigStallKillSeconds config `shouldBe` Nothing

  it "falls back to the defaults for invalid values" $ do
    let entries =
          [ ("QUALITY_GATE_POLL_SECONDS", "abc"),
            ("QUALITY_GATE_STALL_WARN_SECONDS", "-5"),
            ("QUALITY_GATE_STALL_KILL_SECONDS", "1x2")
          ]
    config <- gateWatchdogConfigFrom (fakeLookup entries) ["true"]
    watchProcessConfigPollSeconds config `shouldBe` 1
    watchProcessConfigStallWarnSeconds config `shouldBe` 120
    watchProcessConfigStallKillSeconds config `shouldBe` Just 900
  where
    fakeLookup entries name = pure (lookup name entries)
