module Simula.Wayland.StackSpec (spec) where

import Godot.Enums.K (Key (..))
import Godot.Enums.M (MouseButton (..))
import Simula.Wayland.Stack
import Test.Hspec

spec :: Spec
spec = do
  it "tells how the pointer has moved" $
    map (uncurry pointerStep) [(Nothing, Just 'a'), (Just 'a', Just 'a'), (Just 'a', Just 'b'), (Just 'a', Nothing), (Nothing, Nothing)]
      `shouldBe` [Entered, Moved, Entered, Left', Stayed]

  it "knows the buttons of the wheel" $ do
    wheel MouseButtonWheelUp `shouldBe` Just (Scroll True (-15) (-1))
    wheel MouseButtonLeft `shouldBe` Nothing

  it "waits after a slow copy only" $
    map cooldownAfter [1, 4, 9, 40] `shouldBe` [0, 0, 2, 9]

  describe "nearest" $ do
    it "chooses the hit which is the nearest along the ray" $
      nearest [('a', 3, 1, 1), ('b', 1.5, 2, 2), ('c', 2, 3, 3 :: Double)] `shouldBe` Just ('b', 1.5, 2, 2)
    it "chooses the first of two which are equally near" $
      nearest [('a', 2, 1, 1), ('b', 2, 2, 2 :: Double)] `shouldBe` Just ('a', 2, 1, 1)
    it "chooses nothing without a hit" $
      nearest ([] :: [(Char, Float, Double, Double)]) `shouldBe` Nothing

  describe "markerReach" $ do
    it "stops a little short of the window which the ray hits" $
      markerReach (Just 2) 1.5 `shouldBe` 1.997
    it "goes a little way ahead when the ray hits nothing" $
      markerReach Nothing 1.5 `shouldBe` 1.5

  describe "moveCursor" $ do
    it "moves the cursor by the amount" $
      moveCursor (1280, 720) (100, 200) (10, -20) `shouldBe` (110, 180)
    it "keeps the cursor inside of the window" $ do
      moveCursor (1280, 720) (1270, 10) (50, -50) `shouldBe` (1280, 0)
      moveCursor (1280, 720) (5, 715) (-50, 50) `shouldBe` (0, 720)

  describe "nextFocus" $ do
    it "gives the focus to the newest window which is left" $
      nextFocus 3 [(1, True), (2, True), (3, True :: Bool)] `shouldBe` Just (2 :: Int)
    it "leaves out the windows which are not shown" $
      nextFocus 3 [(1, True), (2, False), (3, True)] `shouldBe` Just (1 :: Int)
    it "chooses the newest, not the one next to it, when an older window goes" $
      nextFocus 1 [(1, True), (2, True), (3, True)] `shouldBe` Just (3 :: Int)
    it "gives the focus to no one when no window is left" $
      nextFocus 1 [(1, True), (2, False)] `shouldBe` (Nothing :: Maybe Int)

  describe "uvScale" $ do
    it "shows the whole texture of a window as wide as it" $
      uvScale 500 500 `shouldBe` 1
    it "shows the part of a wider texture which the window takes" $
      uvScale 500 512 `shouldBe` 500 / 512
    it "does not divide by zero" $
      uvScale 10 0 `shouldBe` 10

  describe "hotkeyOf" $ do
    it "knows the keys of the compositor" $
      map hotkeyOf [KeyF1, KeyF2, KeyF3] `shouldBe` [Just StartTerminal, Just CloseFocused, Just ToggleCapture]
    it "leaves the other keys to the clients" $
      map hotkeyOf [KeyA, KeyN, KeyDelete, KeyEscape, KeyF4] `shouldBe` replicate 5 Nothing

  describe "keyRoute" $ do
    it "runs a key of the compositor when it is pressed" $
      keyRoute KeyF1 True False `shouldBe` RunHotkey StartTerminal
    it "swallows the release and the repeat of a key of the compositor" $ do
      keyRoute KeyF1 False False `shouldBe` SwallowHotkey
      keyRoute KeyF1 True True `shouldBe` SwallowHotkey
    it "gives the other keys to the client, pressed or released" $ do
      keyRoute KeyN True False `shouldBe` ToClient
      keyRoute KeyN False False `shouldBe` ToClient
    it "does not repeat the keys of a client, as the client repeats them" $
      keyRoute KeyN True True `shouldBe` Ignore

  describe "buttonEvent" $ do
    it "presses and releases the buttons of the pointer" $ do
      buttonEvent MouseButtonLeft True `shouldBe` Just (PressButton 0x110 True)
      buttonEvent MouseButtonLeft False `shouldBe` Just (PressButton 0x110 False)
      buttonEvent MouseButtonRight True `shouldBe` Just (PressButton 0x111 True)
      buttonEvent MouseButtonMiddle False `shouldBe` Just (PressButton 0x112 False)
    it "scrolls once, with the press of the wheel" $ do
      buttonEvent MouseButtonWheelDown True `shouldBe` Just (ScrollStep (Scroll True 15 1))
      buttonEvent MouseButtonWheelDown False `shouldBe` Nothing
    it "scrolls sideways with the wheel to the sides" $
      buttonEvent MouseButtonWheelLeft True `shouldBe` Just (ScrollStep (Scroll False (-15) (-1)))
    it "ignores the buttons which do nothing" $
      buttonEvent MouseButtonXbutton1 True `shouldBe` Nothing
