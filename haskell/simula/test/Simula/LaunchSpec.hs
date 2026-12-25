module Simula.LaunchSpec (spec) where

import Simula.Launch (Launch (..), capturesMouse, clientEnvironment, decide, startsCompositor)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "decide" $ do
    it "starts VR when nothing is set" $
      decide False Nothing Nothing `shouldBe` WithVR
    it "stays on the desktop under rr" $
      decide False (Just "") Nothing `shouldBe` DesktopOnly
    it "stays on the desktop in the debug mode" $
      decide False Nothing (Just "1") `shouldBe` DesktopOnly
    it "runs the smoke test when it is asked for" $
      decide True Nothing Nothing `shouldBe` Smoke
    it "prefers the smoke test over the other variables" $
      decide True (Just "1") (Just "1") `shouldBe` Smoke

    describe "startsCompositor" $
      it "runs the compositor except in the smoke test, which has no Vulkan renderer" $
        map startsCompositor [WithVR, DesktopOnly, Smoke] `shouldBe` [True, True, False]

    describe "capturesMouse" $ do
      it "captures the mouse of a player who wears the headset" $
        capturesMouse WithVR True False `shouldBe` True
      it "leaves the mouse alone when the headset did not start" $
        capturesMouse WithVR False False `shouldBe` False
      it "leaves the mouse alone on the desktop and in the smoke test" $ do
        capturesMouse DesktopOnly True False `shouldBe` False
        capturesMouse Smoke True False `shouldBe` False
      it "captures the mouse on the headless display server, with or without a headset" $ do
        capturesMouse WithVR False True `shouldBe` True
        capturesMouse WithVR True True `shouldBe` True
        capturesMouse DesktopOnly False True `shouldBe` True
      it "does not capture it in the smoke test, which has no compositor" $
        capturesMouse Smoke False True `shouldBe` False

  describe "clientEnvironment" $ do
    it "puts the display of Simula in the place of the one of the environment" $
      clientEnvironment [] "wayland-9" Nothing [("HOME", "/h"), ("WAYLAND_DISPLAY", "wayland-1")]
        `shouldBe` [("WAYLAND_DISPLAY", "wayland-9"), ("HOME", "/h")]
    it "hides the variables which the configuration names" $
      clientEnvironment ["HYPRLAND_INSTANCE_SIGNATURE", "SWAYSOCK"] "wayland-9" Nothing [("HYPRLAND_INSTANCE_SIGNATURE", "abc"), ("SWAYSOCK", "/run/sway"), ("HOME", "/h")]
        `shouldBe` [("WAYLAND_DISPLAY", "wayland-9"), ("HOME", "/h")]
    it "hides nothing which the configuration does not name" $
      clientEnvironment ["SWAYSOCK"] "wayland-9" Nothing [("HYPRLAND_INSTANCE_SIGNATURE", "abc"), ("SWAYSOCK", "/run/sway"), ("HOME", "/h")]
        `shouldBe` [("WAYLAND_DISPLAY", "wayland-9"), ("HYPRLAND_INSTANCE_SIGNATURE", "abc"), ("HOME", "/h")]
    it "hides no variable of a compositor when the configuration names none" $
      clientEnvironment [] "wayland-9" Nothing [("HYPRLAND_INSTANCE_SIGNATURE", "abc"), ("HYPRLAND_CMD", "Hyprland"), ("HOME", "/h")]
        `shouldBe` [("WAYLAND_DISPLAY", "wayland-9"), ("HYPRLAND_INSTANCE_SIGNATURE", "abc"), ("HYPRLAND_CMD", "Hyprland"), ("HOME", "/h")]
    it "leaves the display of the environment alone without an X server of Simula" $
      clientEnvironment [] "wayland-9" Nothing [("DISPLAY", ":0"), ("HOME", "/h")]
        `shouldBe` [("WAYLAND_DISPLAY", "wayland-9"), ("DISPLAY", ":0"), ("HOME", "/h")]
    it "points an X11 client to the X server of Simula" $
      clientEnvironment [] "wayland-9" (Just ":7") [("DISPLAY", ":0"), ("HOME", "/h")]
        `shouldBe` [("WAYLAND_DISPLAY", "wayland-9"), ("DISPLAY", ":7"), ("HOME", "/h")]
