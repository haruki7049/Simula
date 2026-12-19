module Simula.WindowSpec (spec) where

import Godot.Types (Vector3 (..))
import Simula.Window
  ( Frame (Frame, frameX, frameZ),
    approach,
    approachAngle,
    childCenter,
    displayScale,
    facingHead,
    forwardOf,
    frameOfRows,
    grabOffset,
    grabbedPose,
    headAxes,
    initialSize,
    layerDepth,
    logicalSize,
    outputPixels,
    pixelsPerMeter,
    placeAhead,
    quadSize,
    rayHit,
    requestedSize,
    scaleOfFrame,
    scaledBy,
    spreadAngle,
    surfaceUnits,
    turnAround,
    unscaled,
    viewHeight,
    viewWidth,
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

near :: Float -> Float -> Bool
near a b = abs (a - b) < 1.0e-5

nearPoint :: Vector3 -> Vector3 -> Bool
nearPoint (Vector3 a b c) (Vector3 d e f) = near a d && near b e && near c f

-- | A window which faces +Z, as a quad does without a rotation.
facingBack :: Frame
facingBack = Frame (Vector3 0 1 (-2)) (Vector3 1 0 0) (Vector3 0 1 0) (Vector3 0 0 1)

-- | The size of the quad of a buffer with the scale, in meters.
quadSize' :: Int -> (Int, Int) -> (Float, Float)
quadSize' scale size = let (w, h) = logicalSize scale size in quadSize w h pixelsPerMeter

spec :: Spec
spec = do
  describe "quadSize" $
    it "divides the pixels by the density" $
      quadSize 1280 720 1000 `shouldBe` (1.28, 0.72)

  describe "logicalSize" $ do
    it "is the size of the buffer at a scale of 1" $
      logicalSize 1 (1280, 720) `shouldBe` (1280, 720)
    it "divides the buffer by its scale" $ do
      logicalSize 2 (400, 200) `shouldBe` (200, 100)
      logicalSize 3 (900, 300) `shouldBe` (300, 100)
    it "gives a window of the same size in the room whatever the scale is" $
      -- A client which draws twice as many pixels for the same window is as large
      quadSize' 2 (400, 200) `shouldBe` quadSize' 1 (200, 100)
    it "takes a scale which is below 1 as 1" $ do
      logicalSize 0 (200, 100) `shouldBe` (200, 100)
      logicalSize (-2) (200, 100) `shouldBe` (200, 100)
    it "is at least a unit wide and high" $
      logicalSize 4 (2, 3) `shouldBe` (1, 1)

  describe "surfaceUnits" $ do
    it "takes the size which wlroots gives, which a viewport may have set" $
      -- A buffer of 5120 by 3888 pixels at a scale of 1 which is given a size of 1280 by 972 units
      surfaceUnits (Just (1280, 972)) 1 (5120, 3888) `shouldBe` (1280, 972)
    it "takes the size of a buffer divided by its scale when nothing sets another" $
      surfaceUnits (Just (200, 100)) 2 (400, 200) `shouldBe` (200, 100)
    it "works the size out from the buffer when wlroots tells none" $ do
      surfaceUnits Nothing 2 (400, 200) `shouldBe` (200, 100)
      surfaceUnits (Just (0, 0)) 2 (400, 200) `shouldBe` (200, 100)
      surfaceUnits (Just (200, 0)) 2 (400, 200) `shouldBe` (200, 100)

  describe "outputPixels" $ do
    it "is the size in units at a scale of 1" $
      outputPixels 1 (1920, 1080) `shouldBe` (1920, 1080)
    it "has as many times the pixels as the scale says, for the same units" $ do
      outputPixels 2 (1920, 1080) `shouldBe` (3840, 2160)
      -- What a client draws for those units at that scale is as large as at a scale of 1
      logicalSize 2 (outputPixels 2 (1920, 1080)) `shouldBe` (1920, 1080)
    it "takes a scale which is below 1 as 1" $
      outputPixels 0 (1920, 1080) `shouldBe` (1920, 1080)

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

  describe "forwardOf" $ do
    it "looks along -Z without a rotation" $
      forwardOf (Vector3 1 0 0) (Vector3 0 1 0) (Vector3 0 0 1) `shouldBe` Vector3 0 0 (-1)
    it "looks along -X after a quarter turn to the left" $ do
      -- The rows which the engine reports for a rotation of +90 degrees around Y
      let Vector3 x y z = forwardOf (Vector3 0 0 1) (Vector3 0 1 0) (Vector3 (-1) 0 0)
      (x, y, z) `shouldBe` (-1, 0, 0)

  describe "childCenter" $ do
    it "puts a surface of the size of its parent at the center" $
      childCenter (200, 100) (0, 0) (200, 100) 100 `shouldBe` (0, 0)
    it "puts a surface at the top left corner when it is placed there" $ do
      -- A 40x20 surface in the corner of a 200x100 quad: its center is 80 pixels
      -- left of the center and 40 pixels up.
      let (x, y) = childCenter (200, 100) (0, 0) (40, 20) 100
      (x, y) `shouldSatisfy` (\(a, b) -> near a (-0.8) && near b 0.4)
    it "moves to the right and down with the offset" $ do
      let (x, y) = childCenter (200, 100) (30, 10) (40, 20) 100
      (x, y) `shouldSatisfy` (\(a, b) -> near a (-0.5) && near b 0.3)
    it "may go beyond the quad it sits on" $ do
      let (x, _) = childCenter (200, 100) (190, 0) (40, 20) 100
      x `shouldSatisfy` (> 1)

  describe "layerDepth" $
    it "puts a surface in front of its parent" $
      layerDepth `shouldSatisfy` (> 0)

  describe "spreadAngle" $ do
    it "puts the first window straight ahead" $
      spreadAngle 0 `shouldBe` 0
    it "puts the next ones to the left and to the right by turns" $ do
      spreadAngle 1 `shouldSatisfy` (> 0)
      spreadAngle 2 `shouldSatisfy` (< 0)
      spreadAngle 1 `shouldSatisfy` near (negate (spreadAngle 2))
    it "goes further each time" $
      abs (spreadAngle 3) `shouldSatisfy` (> abs (spreadAngle 1))
    it "uses the places again after nine" $
      spreadAngle 9 `shouldBe` spreadAngle 0

  describe "turnAround" $ do
    it "turns -Z to -X for a quarter turn to the left" $
      turnAround (pi / 2) (Vector3 0 0 (-1)) `shouldSatisfy` nearPoint (Vector3 (-1) 0 0)
    it "leaves the height alone" $
      turnAround 1 (Vector3 0 3 0) `shouldSatisfy` nearPoint (Vector3 0 3 0)

  describe "frameOfRows" $
    it "makes the axes of the columns of the matrix" $ do
      -- The rows of a rotation of +90 degrees around Y: the Z axis points to +X
      let frame = frameOfRows (Vector3 0 0 0) (Vector3 0 0 1) (Vector3 0 1 0) (Vector3 (-1) 0 0)
      frameZ frame `shouldSatisfy` nearPoint (Vector3 1 0 0)
      frameX frame `shouldSatisfy` nearPoint (Vector3 0 0 (-1))

  describe "rayHit" $ do
    it "hits the middle of a window which is straight ahead" $ do
      let Just (distance, x, y) = rayHit facingBack (1280, 720) 1000 (Vector3 0 1 0) (Vector3 0 0 (-1))
      distance `shouldSatisfy` near 2
      (x, y) `shouldBe` (640, 360)
    it "finds the position in pixels from the top left corner" $ do
      -- 0.32 m to the right and 0.18 m up of the middle: a quarter of the way
      let Just (_, x, y) = rayHit facingBack (1280, 720) 1000 (Vector3 0.32 1.18 0) (Vector3 0 0 (-1))
      (x, y) `shouldSatisfy` (\(a, b) -> abs (a - 960) < 0.01 && abs (b - 180) < 0.01)
    it "misses a window beside the ray" $
      rayHit facingBack (1280, 720) 1000 (Vector3 2 1 0) (Vector3 0 0 (-1)) `shouldBe` Nothing
    it "does not hit the back of a window" $
      rayHit facingBack (1280, 720) 1000 (Vector3 0 1 (-4)) (Vector3 0 0 1) `shouldBe` Nothing
    it "does not hit a window which is behind the origin of the ray" $
      rayHit facingBack (1280, 720) 1000 (Vector3 0 1 (-3)) (Vector3 0 0 (-1)) `shouldBe` Nothing

  describe "approach" $ do
    it "covers a part of the distance" $ do
      let moved = approach 4 0.25 0 1
      moved `shouldSatisfy` (\v -> v > 0.6 && v < 0.7)
    it "does not move with no time" $
      approach 4 0 3 10 `shouldSatisfy` near 3
    it "reaches the same place whether the time is split or not" $ do
      let once = approach 4 0.2 0 1
          twice = approach 4 0.1 (approach 4 0.1 0 1) 1
      once `shouldSatisfy` near twice

  describe "approachAngle" $ do
    it "takes the shorter way around" $ do
      -- From just under pi to just over -pi is a short step forward, not a turn back
      let moved = approachAngle 4 0.25 3 (-3)
      moved `shouldSatisfy` (> 3)
    it "ends at the target" $
      approachAngle 4 100 0.5 1.5 `shouldSatisfy` near 1.5

  describe "facingHead" $ do
    it "puts the window straight ahead of a camera which looks level, as placeAhead does" $ do
      let (Vector3 x y z, yaw, pitch) = facingHead (Vector3 1 1.6 2) (Vector3 0 0 (-1)) 1.5
      (x, y, z) `shouldSatisfy` (\(a, b, c) -> near a 1 && near b 1.6 && near c 0.5)
      (yaw, pitch) `shouldSatisfy` (\(a, b) -> near a 0 && near b 0)
    it "goes up with a camera which looks up, and tilts to face it" $ do
      -- 30 degrees upward
      let (Vector3 x y z, yaw, pitch) = facingHead (Vector3 0 0 0) (Vector3 0 0.5 (-0.8660254)) 2
      (x, y, z) `shouldSatisfy` (\(a, b, c) -> near a 0 && near b 1 && near c (-1.7320508))
      pitch `shouldSatisfy` near (30 * pi / 180)
      yaw `shouldSatisfy` near 0
    it "goes down with a camera which looks down" $ do
      let (Vector3 _ y _, _, pitch) = facingHead (Vector3 0 0 0) (Vector3 0 (-0.5) (-0.8660254)) 2
      y `shouldSatisfy` near (-1)
      pitch `shouldSatisfy` near (negate (30 * pi / 180))
    it "turns with the camera" $ do
      let (Vector3 x _ z, yaw, _) = facingHead (Vector3 0 0 0) (Vector3 1 0 0) 2
      (x, z) `shouldSatisfy` (\(a, b) -> near a 2 && near b 0)
      sin yaw `shouldSatisfy` near (-1)
    it "has no yaw for a camera which looks straight up" $ do
      let (_, yaw, pitch) = facingHead (Vector3 0 0 0) (Vector3 0 1 0) 1
      yaw `shouldSatisfy` near 0
      pitch `shouldSatisfy` near (pi / 2)

  describe "headAxes" $ do
    it "is +X to the right and +Y upward, without a turn" $ do
      let (right, up) = headAxes 0 0
      right `shouldSatisfy` (`nearPoint` Vector3 1 0 0)
      up `shouldSatisfy` (`nearPoint` Vector3 0 1 0)
    it "leans the up axis away from the player when the window looks up" $ do
      -- A window which is raised looks down at the player: its top leans back, away from the player
      let (_, Vector3 _ y z) = headAxes 0 (30 * pi / 180)
      y `shouldSatisfy` near (cos (30 * pi / 180))
      z `shouldSatisfy` near (sin (30 * pi / 180))
    it "keeps the axes at right angles" $ do
      let (Vector3 a b c, Vector3 d e f) = headAxes 0.7 0.4
      (a * d + b * e + c * f) `shouldSatisfy` near 0

  describe "viewHeight" $ do
    it "is the height of the view which the angle makes at the distance of the windows" $
      -- 2 * 1.5 m * tan 15 degrees = 0.8038 m, at 1000 pixels to the meter
      viewHeight 15 `shouldBe` 804
    it "grows with the angle" $
      viewHeight 10 `shouldSatisfy` (< viewHeight 15)
    it "takes an angle which is too small or too large to be the nearest allowed" $ do
      viewHeight 0 `shouldBe` viewHeight 1
      viewHeight (-5) `shouldBe` viewHeight 1
      viewHeight 90 `shouldBe` viewHeight 80

  describe "viewWidth" $ do
    it "is the width of the view which the angle makes at the distance of the windows" $
      -- 2 * 1.5 m * tan 25 degrees = 1.399 m, at 1000 pixels to the meter
      viewWidth 25 `shouldBe` 1399
    it "is held between 1 and 80 degrees" $ do
      viewWidth 0 `shouldBe` viewWidth 1
      viewWidth 90 `shouldBe` viewWidth 80

  describe "scaledBy" $ do
    it "makes the window a tenth larger with a step of the wheel, or smaller" $ do
      scaledBy 1 1 `shouldSatisfy` near 1.1
      scaledBy (-1) 1 `shouldSatisfy` near (1 / 1.1)
    it "turns back to where it began" $
      scaledBy (-3) (scaledBy 3 1) `shouldSatisfy` near 1
    it "is held between a quarter and four times the size" $ do
      scaledBy (-100) 1 `shouldBe` 0.25
      scaledBy 100 1 `shouldBe` 4

  describe "initialSize" $ do
    it "lets the client choose without a size in the configuration" $
      initialSize Nothing `shouldBe` (0, 0)
    it "is the size of the configuration" $
      initialSize (Just (900, 600)) `shouldBe` (900, 600)

  describe "requestedSize" $ do
    it "is the size at the start without a zoom" $
      requestedSize (800, 600) 1 `shouldBe` (800, 600)
    it "grows and shrinks both sides with the zoom, to whole pixels" $ do
      requestedSize (800, 600) 1.5 `shouldBe` (1200, 900)
      requestedSize (800, 600) 0.25 `shouldBe` (200, 150)
      requestedSize (801, 601) 1.1 `shouldBe` (881, 661)
    it "never asks for nothing" $
      requestedSize (1, 1) 0.25 `shouldBe` (1, 1)

  describe "displayScale" $ do
    it "shows a window as it is when the client has done as it was asked" $
      displayScale 2 (1600, 1200) (1600, 1200) `shouldSatisfy` near 1
    it "shows a window as much larger as it was asked to be when the client has not" $ do
      displayScale 2 (1600, 1200) (800, 600) `shouldSatisfy` near 2
      displayScale 0.5 (400, 300) (800, 600) `shouldSatisfy` near 0.5
    it "is in between when the client has done part of it, as one which keeps to whole cells does" $
      displayScale 2 (1600, 1200) (1596, 1200) `shouldSatisfy` near (1600 / 1596)
    it "leaves a window which is not zoomed as it is, whatever the client makes its size" $
      displayScale 1 (800, 600) (1000, 700) `shouldBe` 1
    it "treats a zoom which has come back to 1 by steps as none" $
      displayScale (scaledBy (-3) (scaledBy 3 1)) (800, 600) (1000, 700) `shouldBe` 1
    it "does not divide by zero" $
      displayScale 2 (1600, 1200) (0, 0) `shouldBe` 1

  describe "grabOffset" $ do
    it "is nothing where the center is held" $
      grabOffset (1000, 600) (500, 300) 1 `shouldBe` (0, 0)
    it "puts the center to the right of a point on the left, and above one at the bottom" $ do
      -- 100 pixels to the left of the center and 50 pixels below it
      let (right, up) = grabOffset (1000, 600) (400, 350) 1
      right `shouldSatisfy` near 0.1
      up `shouldSatisfy` near 0.05
    it "grows with the scale" $ do
      let (right, _) = grabOffset (1000, 600) (400, 300) 2
      right `shouldSatisfy` near 0.2

  describe "grabbedPose" $ do
    it "puts the held point straight ahead, and faces the player, when the center is held" $ do
      let (position, yaw, pitch) = grabbedPose (Vector3 0 1.6 0) (Vector3 0 0 (-1)) 1.5 (0, 0)
      position `shouldSatisfy` nearPoint (Vector3 0 1.6 (-1.5))
      yaw `shouldSatisfy` near 0
      pitch `shouldSatisfy` near 0
    it "keeps the center at its offset from the held point, as the player sees it" $ do
      let (position, _, _) = grabbedPose (Vector3 0 1.6 0) (Vector3 0 0 (-1)) 1.5 (0.2, 0.1)
      position `shouldSatisfy` nearPoint (Vector3 0.2 1.7 (-1.5))
    it "turns with the direction of the ray" $ do
      -- To the left of the player, which is where yaw is positive
      let (_, yaw, _) = grabbedPose (Vector3 0 0 0) (Vector3 (-1) 0 0) 1.5 (0, 0)
      yaw `shouldSatisfy` near (pi / 2)

  describe "scaleOfFrame and unscaled" $ do
    it "read the scale from the length of the axes" $
      scaleOfFrame (Frame (Vector3 0 0 0) (Vector3 2 0 0) (Vector3 0 2 0) (Vector3 0 0 2)) `shouldSatisfy` near 2
    it "give axes of length one" $
      scaleOfFrame (unscaled (Frame (Vector3 0 0 0) (Vector3 2 0 0) (Vector3 0 2 0) (Vector3 0 0 2))) `shouldSatisfy` near 1
    it "let a window which is twice as large be hit twice as far from its center" $ do
      -- 1 m wide at a scale of 2 is 2 m wide: a ray 0.75 m from the center hits it
      let frame = Frame (Vector3 0 0 (-2)) (Vector3 2 0 0) (Vector3 0 2 0) (Vector3 0 0 2)
          hit = rayHit (unscaled frame) (1000, 1000) (pixelsPerMeter / scaleOfFrame frame) (Vector3 0.75 0 0) (Vector3 0 0 (-1))
      fmap (\(_, x, _) -> x) hit `shouldBe` Just 875
