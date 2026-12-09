module Simula.LaunchSpec (spec) where

import Simula.Launch (Launch (..), capturesMouse, clientEnvironment, decide, startsCompositor)
import Test.Hspec

spec :: Spec
spec = do
  describe "decide" $ do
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

    describe "startsCompositor" $
      it "runs the compositor except in the smoke test, which has no Vulkan renderer" $
        map startsCompositor [WithVR, DesktopOnly, Smoke] `shouldBe` [True, True, False]

    describe "capturesMouse" $ do
      it "captures the mouse of a player who wears the headset" $
        capturesMouse WithVR True `shouldBe` True
      it "leaves the mouse alone when the headset did not start" $
        capturesMouse WithVR False `shouldBe` False
      it "leaves the mouse alone on the desktop and in the smoke test" $ do
        capturesMouse DesktopOnly True `shouldBe` False
        capturesMouse Smoke True `shouldBe` False

  describe "clientEnvironment" $ do
    it "puts the display of Simula in the place of the one of the environment" $
      clientEnvironment "wayland-9" [("HOME", "/h"), ("WAYLAND_DISPLAY", "wayland-1")]
        `shouldBe` [("WAYLAND_DISPLAY", "wayland-9"), ("HOME", "/h")]
    it "does not tell a client of the Hyprland which Simula runs under" $
      clientEnvironment "wayland-9" [("HYPRLAND_INSTANCE_SIGNATURE", "abc"), ("HOME", "/h")]
        `shouldBe` [("WAYLAND_DISPLAY", "wayland-9"), ("HOME", "/h")]
