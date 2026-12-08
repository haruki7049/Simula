module Simula.LaunchSpec (spec) where

import Simula.Launch (Launch (..), decide)
import Test.Hspec

spec :: Spec
spec = describe "decide" $ do
  it "starts VR when nothing is set" $
    decide Nothing Nothing Nothing `shouldBe` WithVR
  it "stays on the desktop under rr" $
    decide Nothing (Just "") Nothing `shouldBe` DesktopOnly
  it "stays on the desktop in the debug mode" $
    decide Nothing Nothing (Just "1") `shouldBe` DesktopOnly
  it "runs the smoke test only for SIMULA_SMOKE=1" $ do
    decide (Just "1") Nothing Nothing `shouldBe` Smoke
    decide (Just "0") Nothing Nothing `shouldBe` WithVR
    decide (Just "") Nothing Nothing `shouldBe` WithVR
  it "prefers the smoke test over the other variables" $
    decide (Just "1") (Just "1") (Just "1") `shouldBe` Smoke
