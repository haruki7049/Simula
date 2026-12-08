module Simula.WindowSpec (spec) where

import Godot.Types (Vector3 (..))
import Simula.Window
import Test.Hspec

near :: Float -> Float -> Bool
near a b = abs (a - b) < 1.0e-5

spec :: Spec
spec = do
  describe "quadSize" $
    it "divides the pixels by the density" $
      quadSize 1280 720 1000 `shouldBe` (1.28, 0.72)

  describe "placeAhead" $ do
    it "puts the window in front of the camera at the height of its eyes" $ do
      let (Vector3 x y z, _) = placeAhead (Vector3 1 1.6 2) (Vector3 0 0 (-1)) 1.5
      (x, y, z) `shouldBe` (1, 1.6, 0.5)
    it "faces the front of the window to the camera" $ do
      -- The camera looks along -Z, so the window turns its +Z side back to it.
      let (_, yaw) = placeAhead (Vector3 0 1.6 0) (Vector3 0 0 (-1)) 1.5
      yaw `shouldSatisfy` near 0
    it "turns with the camera" $ do
      let (Vector3 x _ z, yaw) = placeAhead (Vector3 0 0 0) (Vector3 1 0 0) 2
      (x, z) `shouldSatisfy` (\(a, b) -> near a 2 && near b 0)
      -- Its +Z side points to (-1, 0, 0): sin yaw = -1
      sin yaw `shouldSatisfy` near (-1)
    it "ignores the tilt of the camera" $ do
      let (Vector3 x y z, _) = placeAhead (Vector3 0 1 0) (Vector3 0 (-0.7) (-0.7)) 1
      (x, y) `shouldSatisfy` (\(a, b) -> near a 0 && near b 1)
      z `shouldSatisfy` near (-1)
    it "has a fallback for a camera which looks straight down" $ do
      let (Vector3 x _ z, _) = placeAhead (Vector3 0 1 0) (Vector3 0 (-1) 0) 1
      (x, z) `shouldBe` (0, -1)

  describe "Registry" $ do
    it "numbers the windows from 1" $ do
      let (first, registry) = spawn emptyRegistry
          (second, registry') = spawn registry
      (first, second) `shouldBe` (1, 2)
      openWindows registry' `shouldBe` [1, 2]
    it "closes the newest window" $ do
      let (_, one) = spawn emptyRegistry
          (_, two) = spawn one
          (closed, left) = closeLast two
      closed `shouldBe` Just 2
      openWindows left `shouldBe` [1]
    it "closes nothing when there is no window" $
      closeLast emptyRegistry `shouldBe` (Nothing, emptyRegistry)
    it "does not use a number twice" $ do
      let (_, one) = spawn emptyRegistry
          (_, left) = closeLast one
          (number, _) = spawn left
      number `shouldBe` 2

  describe "windowName" $
    it "puts the number after the word" $
      windowName 3 `shouldBe` "Window3"

  describe "checkerTiles" $ do
    it "has a tile for each square" $
      length (checkerTiles 8 4) `shouldBe` 32
    it "starts with a light tile and alternates" $ do
      take 3 (map tileDark (checkerTiles 8 4)) `shouldBe` [False, True, False]
      map tileDark (take 2 (drop 8 (checkerTiles 8 4))) `shouldBe` [True, False]

  describe "forwardOf" $ do
    it "looks along -Z without a rotation" $
      forwardOf (Vector3 1 0 0) (Vector3 0 1 0) (Vector3 0 0 1) `shouldBe` Vector3 0 0 (-1)
    it "looks along -X after a quarter turn to the left" $ do
      -- The rows which the engine reports for a rotation of +90 degrees around Y
      let Vector3 x y z = forwardOf (Vector3 0 0 1) (Vector3 0 1 0) (Vector3 (-1) 0 0)
      (x, y, z) `shouldBe` (-1, 0, 0)
