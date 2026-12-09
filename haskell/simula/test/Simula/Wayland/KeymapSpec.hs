module Simula.Wayland.KeymapSpec (spec) where

import Data.List (nub)
import Data.Maybe (mapMaybe)
import Godot.Enumeration (fromRaw)
import Godot.Enums.K (Key (..))
import Godot.Enums.M (MouseButton (..))
import Simula.Wayland.Keymap (evdevButton, evdevKey)
import Test.Hspec

spec :: Spec
spec = do
  describe "evdevKey" $ do
    it "maps the letters to the codes of their positions on the keyboard" $ do
      evdevKey KeyA `shouldBe` Just 30
      evdevKey KeyQ `shouldBe` Just 16
      evdevKey KeyZ `shouldBe` Just 44
    it "maps the digits, where 0 comes after 9" $ do
      evdevKey Key1 `shouldBe` Just 2
      evdevKey Key9 `shouldBe` Just 10
      evdevKey Key0 `shouldBe` Just 11
    it "maps the function keys, which are not contiguous after F10" $ do
      evdevKey KeyF1 `shouldBe` Just 59
      evdevKey KeyF10 `shouldBe` Just 68
      evdevKey KeyF11 `shouldBe` Just 87
      evdevKey KeyF12 `shouldBe` Just 88
    it "maps the keys that are not characters" $ do
      evdevKey KeyEnter `shouldBe` Just 28
      evdevKey KeyEscape `shouldBe` Just 1
      evdevKey KeySpace `shouldBe` Just 57
    it "maps the grave key, which Godot may report as KeyQuoteleft or as KeySection" $ do
      evdevKey KeyQuoteleft `shouldBe` Just 41
      evdevKey KeySection `shouldBe` Just 41
    it "knows nothing about a key it does not list" $
      evdevKey KeyMenu `shouldBe` Nothing
    it "gives every key its own code" $ do
      let codes = mapMaybe (evdevKey . fromRaw) ([32 .. 96] ++ [4194305 .. 4194343])
      length (nub codes) `shouldBe` length codes

  describe "evdevButton" $
    it "maps left, right and middle, and nothing else" $ do
      map evdevButton [MouseButtonLeft, MouseButtonRight, MouseButtonMiddle] `shouldBe` [Just 0x110, Just 0x111, Just 0x112]
      -- The wheel is scrolled, not pressed
      map evdevButton [MouseButtonNone, MouseButtonWheelUp, MouseButtonWheelDown, MouseButtonWheelLeft, MouseButtonWheelRight, MouseButtonXbutton1] `shouldBe` replicate 6 Nothing
