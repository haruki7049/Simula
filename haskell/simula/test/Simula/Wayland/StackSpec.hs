module Simula.Wayland.StackSpec (spec) where

import Godot.Enums.K (Key (..))
import Godot.Enums.M (MouseButton (..))
import Simula.Wayland.Stack
import Test.Hspec
import Wlroots.Buffer (Dmabuf (..), Plane (..))
import Wlroots.LayerShell (Edge (..))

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

  describe "rootOf" $ do
    it "is the window itself when nothing is under it" $
      rootOf [(1, Nothing), (2, Nothing :: Maybe Int)] 2 `shouldBe` 2
    it "goes up through the windows it sits on" $
      rootOf [(1, Nothing), (2, Just 1), (3, Just 2 :: Maybe Int)] 3 `shouldBe` 1
    it "stops at a window which is gone" $
      rootOf [(2, Just 1 :: Maybe Int)] 2 `shouldBe` 1
    it "does not hang in a loop" $
      rootOf [(1, Just 2), (2, Just 1 :: Maybe Int)] 1 `shouldSatisfy` (`elem` [1, 2])

  describe "focusAfter" $ do
    it "gives the focus back to the window which had it before" $
      focusAfter 3 [3, 1, 2] [(1, True), (2, True), (3, True), (4, True :: Bool)] `shouldBe` (Just (1 :: Int))
    it "skips a window which cannot have the focus now" $
      focusAfter 3 [3, 1, 2] [(1, False), (2, True), (3, True :: Bool)] `shouldBe` (Just (2 :: Int))
    it "takes the newest window when none of those which had it is left" $
      focusAfter 3 [3] [(1, True), (2, True), (3, True :: Bool)] `shouldBe` (Just (2 :: Int))
    it "has nobody to give the focus to when no window can have it" $
      focusAfter 3 [3] [(3, True :: Bool)] `shouldBe` (Nothing :: Maybe Int)

  describe "layerSize" $ do
    it "keeps the size which the client asks for" $
      layerSize (1920, 1080) (600, 400) `shouldBe` (600, 400)
    it "fills the output in a direction which the client leaves to it" $ do
      layerSize (1920, 1080) (0, 30) `shouldBe` (1920, 30)
      layerSize (1920, 1080) (200, 0) `shouldBe` (200, 1080)

  describe "layerOffset" $ do
    it "puts a bar anchored to the top at the top of the view" $
      layerOffset (1920, 1080) (1920, 30) [EdgeTop, EdgeLeft, EdgeRight] `shouldBe` (0, 525)
    it "puts a bar anchored to the bottom at the bottom of the view" $
      layerOffset (1920, 1080) (1920, 30) [EdgeBottom, EdgeLeft, EdgeRight] `shouldBe` (0, -525)
    it "puts a surface anchored to a side at that side" $ do
      layerOffset (1920, 1080) (200, 1080) [EdgeLeft, EdgeTop, EdgeBottom] `shouldBe` (-860, 0)
      layerOffset (1920, 1080) (200, 1080) [EdgeRight] `shouldBe` (860, 0)
    it "puts a surface in a corner when it is anchored to two edges which meet" $
      layerOffset (1920, 1080) (400, 100) [EdgeTop, EdgeRight] `shouldBe` (760, 490)
    it "keeps a surface without anchors in the middle" $
      layerOffset (1920, 1080) (382, 322) [] `shouldBe` (0, 0)
    it "keeps a surface which is anchored to both edges of a direction in the middle of it" $
      layerOffset (1920, 1080) (500, 300) [EdgeLeft, EdgeRight] `shouldBe` (0, 0)

  describe "layerOf" $ do
    it "is 0 for a window which sits on nothing" $
      layerOf [(1, Nothing :: Maybe Int)] 1 `shouldBe` 0
    it "counts the windows which it sits on" $
      layerOf [(1, Nothing), (2, Just 1), (3, Just 2 :: Maybe Int)] 3 `shouldBe` 2
    it "does not hang in a loop" $
      layerOf [(1, Just 2), (2, Just 1 :: Maybe Int)] 1 `shouldSatisfy` (>= 0)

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

  describe "noteCopy" $ do
    it "says nothing about copies which work" $
      noteCopy 0 True `shouldBe` (0, Quiet)
    it "says the first failure" $
      noteCopy 0 False `shouldBe` (1, FirstFailure)
    it "does not say the next failures, but counts them" $ do
      map (\failures -> snd (noteCopy failures False)) [1 .. 3] `shouldBe` [Quiet, Quiet, Quiet]
      map (\failures -> fst (noteCopy failures False)) [1 .. 3] `shouldBe` [2, 3, 4]
    it "says again every hundred failures in a row" $ do
      noteCopy 99 False `shouldBe` (100, StillFailing 100)
      noteCopy 199 False `shouldBe` (200, StillFailing 200)
      snd (noteCopy 100 False) `shouldBe` Quiet
    it "says when the copy works again, and how often it failed" $
      noteCopy 7 True `shouldBe` (0, Recovered 7)
    it "counts the failures of a window from the start after it has worked again" $ do
      let steps = scanl (\(failures, _) worked -> noteCopy failures worked) (0, Quiet) [False, False, True, False]
      map snd steps `shouldBe` [Quiet, FirstFailure, Quiet, Recovered 2, FirstFailure]
    it "never leaves a window which fails without a line for it" $ do
      -- The first failure of a run of failures is always said
      let reports = map snd (scanl (\(failures, _) worked -> noteCopy failures worked) (0, Quiet) (replicate 5 False))
      take 2 reports `shouldBe` [Quiet, FirstFailure]

  describe "describeCopyReport" $ do
    it "tells the window, what was copied, its size and the reason at the first failure" $
      describeCopyReport 3 "DMA-BUF" (500, 400) "no" FirstFailure
        `shouldBe` Just "Window 3: the pixels of a DMA-BUF of 500x400 pixels cannot be copied: no"
    it "tells how often it has failed" $
      describeCopyReport 3 "DMA-BUF" (500, 400) "no" (StillFailing 200)
        `shouldBe` Just "Window 3: the pixels still cannot be copied: 200 times in a row (no)"
    it "tells that it works again" $
      describeCopyReport 3 "DMA-BUF" (500, 400) "" (Recovered 9)
        `shouldBe` Just "Window 3: the pixels can be copied again, after 9 failures"
    it "has nothing to say for the rest" $
      describeCopyReport 3 "DMA-BUF" (500, 400) "no" Quiet `shouldBe` Nothing

  describe "fourcc" $ do
    it "spells the codes of the formats" $ do
      fourcc 0x34325258 `shouldBe` "XR24"
      fourcc 0x34325241 `shouldBe` "AR24"
    it "puts a question mark for a byte which is no character" $
      fourcc 0x00415241 `shouldBe` "AR" ++ "A?"

  describe "describeDmabuf" $ do
    it "tells the format, the modifier and the stride" $
      describeDmabuf (Dmabuf 500 500 0x34325258 0 [Plane 7 0 2048])
        `shouldBe` "DMA-BUF (format XR24, modifier 0, stride 2048)"
    it "tells the number of planes when there is not one" $
      describeDmabuf (Dmabuf 500 500 0x34325258 0 [])
        `shouldBe` "DMA-BUF (format XR24, modifier 0, 0 planes)"
