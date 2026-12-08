module Game.InternalSpec (spec) where

import Game.Font (Cell (..))
import Game.Font qualified as Font
import Game.Internal hiding (describe)
import Game.Internal qualified as Internal
import Godot.Core (Color (..), Rect2 (..), Vector2 (..))
import Test.Hspec

-- | Compares two numbers with a tolerance.
closeTo :: (Ord a, Num a, Show a) => a -> a -> a -> Expectation
closeTo tolerance expected actual =
  actual `shouldSatisfy` (\x -> abs (x - expected) <= tolerance)

colorShouldBe :: Color -> (Float, Float, Float, Float) -> Expectation
colorShouldBe (Color r g b a) (er, eg, eb, ea) = do
  closeTo 1e-5 er r
  closeTo 1e-5 eg g
  closeTo 1e-5 eb b
  closeTo 1e-5 ea a

spec :: Spec
spec = do
  describe "lerp" $ do
    it "starts at the first value" $ lerp 2 10 0 `shouldBe` 2
    it "ends at the second value" $ lerp 2 10 1 `shouldBe` 10
    it "interpolates linearly" $ lerp 2 10 0.25 `shouldBe` 4

  describe "fraction" $ do
    it "keeps numbers in [0, 1)" $ closeTo 1e-12 0.25 (fraction 0.25)
    it "drops the integer part" $ closeTo 1e-12 0.5 (fraction 3.5)
    it "is in [0, 1) for negative numbers" $ closeTo 1e-12 0.75 (fraction (-0.25))
    it "is zero for integers" $ fraction 4 `shouldBe` 0

  describe "fromHsv" $ do
    it "is gray without saturation" $
      fromHsv 0.3 0 0.5 1 `colorShouldBe` (0.5, 0.5, 0.5, 1)
    it "is red at hue 0" $
      fromHsv 0 1 1 1 `colorShouldBe` (1, 0, 0, 1)
    it "is green at hue 1/3" $
      fromHsv (1 / 3) 1 1 1 `colorShouldBe` (0, 1, 0, 1)
    it "is blue at hue 2/3" $
      fromHsv (2 / 3) 1 1 1 `colorShouldBe` (0, 0, 1, 1)
    it "wraps the hue around" $
      fromHsv 1 1 1 1 `colorShouldBe` (1, 0, 0, 1)
    it "scales with the value" $
      fromHsv 0 1 0.5 1 `colorShouldBe` (0.5, 0, 0, 1)
    it "passes the alpha through" $
      fromHsv 0 1 1 0.25 `colorShouldBe` (1, 0, 0, 0.25)

  describe "tick" $ do
    it "adds the delta to the clock" $
      tick 0.5 (Clock 1) `shouldBe` Clock 1.5
    it "keeps the clock for a zero delta" $
      tick 0 (Clock 2) `shouldBe` Clock 2

  describe "blockOutline" $ do
    it "has eight corners" $
      length (blockOutline 10) `shouldBe` 8
    it "stays within half a side of the center" $
      all (\(Vector2 x y) -> abs x <= 5 && abs y <= 5) (blockOutline 10)
        `shouldBe` True
    it "is symmetric about the origin" $ do
      let points = blockOutline 10
          Vector2 sx sy = foldr (\(Vector2 x y) (Vector2 ax ay) -> Vector2 (x + ax) (y + ay)) (Vector2 0 0) points
      closeTo 1e-4 0 sx
      closeTo 1e-4 0 sy

  describe "layoutWord" $ do
    let screenSize = Vector2 1280 720
        (side, placements) = layoutWord screenSize "HELLO"
    it "places one block for every lit pixel" $
      length placements `shouldBe` length (Font.layout "HELLO")
    it "numbers the columns like the font" $
      map column placements `shouldBe` map cellColumn (Font.layout "HELLO")
    it "limits the pitch to 34 on a wide screen" $
      closeTo 1e-4 (34 * 0.82) side
    it "shrinks the blocks on a narrow screen" $ do
      let (narrow, _) = layoutWord (Vector2 290 720) "HELLO"
      closeTo 1e-4 (290 * 0.8 / 29 * 0.82) narrow
    it "centers the word horizontally" $ do
      let xs = [x | Placement _ (Vector2 x _) <- placements]
      closeTo 1e-3 640 ((minimum xs + maximum xs) / 2)
    it "centers the word vertically" $ do
      let ys = [y | Placement _ (Vector2 _ y) <- placements]
      closeTo 1e-3 360 ((minimum ys + maximum ys) / 2)
    it "has no blocks for the empty word" $
      snd (layoutWord screenSize "") `shouldBe` []

  describe "blockPose" $ do
    it "starts the wave at zero in column 0 at time 0" $ do
      let pose = blockPose 0 0
      closeTo 1e-6 0 (poseRotation pose)
      closeTo 1e-5 0.925 (poseScale pose)
    it "keeps the scale between 0.75 and 1.1" $
      all
        (\(t, c) -> let s = poseScale (blockPose t c) in s >= 0.75 - 1e-5 && s <= 1.1 + 1e-5)
        [(t / 7, c) | t <- [0 .. 100], c <- [0 .. 28]]
        `shouldBe` True
    it "keeps the tilt within a quarter radian" $
      all
        (\(t, c) -> abs (poseRotation (blockPose (t / 7) c)) <= 0.25 + 1e-9)
        [(t, c) | t <- [0 .. 100], c <- [0 .. 28]]
        `shouldBe` True
    it "is fully opaque" $
      let Color _ _ _ a = poseColor (blockPose 1.234 5) in closeTo 1e-6 1 a

  describe "titlePulse" $ do
    it "is neutral at time 0" $ do
      let (Vector2 sx sy, Color r g b a) = titlePulse 0
      closeTo 1e-6 1 sx
      closeTo 1e-6 1 sy
      (r, g, b) `shouldBe` (1, 1, 1)
      closeTo 1e-6 0.85 a
    it "peaks a quarter period later" $ do
      let (Vector2 sx _, Color _ _ _ a) = titlePulse (pi / 4)
      closeTo 1e-5 1.05 sx
      closeTo 1e-5 1 a

  describe "assemblyDelay" $
    it "grows with the column" $ do
      assemblyDelay (Placement 0 (Vector2 0 0)) `shouldBe` 0
      closeTo 1e-12 0.4 (assemblyDelay (Placement 10 (Vector2 0 0)))

  describe "scenery" $ do
    let screenSize = Vector2 1280 720
        placements = snd (layoutWord screenSize "HELLO")
        shapes = scenery 1.5 screenSize 28 placements
        isRing s = case s of Ring {} -> True; _ -> False
        isSquare s = case s of Square {} -> True; _ -> False
        isSegment s = case s of Segment {} -> True; _ -> False
        isDot s = case s of Dot {} -> True; _ -> False
    it "draws four rings" $
      length (filter isRing shapes) `shouldBe` 4
    it "draws three ghosts of every block" $
      length (filter isSquare shapes) `shouldBe` 3 * length placements
    it "draws 64 segments" $
      length (filter isSegment shapes) `shouldBe` 64
    it "draws a dot at every eighth of the 65 points" $
      length (filter isDot shapes) `shouldBe` 9
    it "draws the rings first and the wave last" $ do
      take 1 shapes `shouldSatisfy` all isRing
      drop (length shapes - 1) shapes `shouldSatisfy` all isDot
    it "keeps the rings between the minimum and maximum radius" $
      all
        (\case Ring _ r _ -> r >= 80 && r <= 1280 * 0.55; _ -> True)
        shapes
        `shouldBe` True
    it "draws no ghosts without blocks" $
      length (filter isSquare (scenery 1.5 screenSize 28 [])) `shouldBe` 0
    it "centers every ring on the screen" $
      [c | Ring c _ _ <- shapes] `shouldBe` replicate 4 (Vector2 640 360)
    it "makes the first ghost of a block at the center stay at the center" $ do
      let center = [Placement 0 (Vector2 640 360)]
          squares = [r | Square r _ <- scenery 0 screenSize 28 center]
      all (\(Rect2 (Vector2 x y) (Vector2 w h)) -> abs (x + w / 2 - 640) < 1e-3 && abs (y + h / 2 - 360) < 1e-3) squares
        `shouldBe` True

  describe "texts" $ do
    it "names the blocks by index" $
      blockName 7 `shouldBe` "Block7"
    it "describes the engine and the machine" $
      Internal.describe "4.5" "Linux" 8 "x11" 95
        `shouldBe` ["4.5", "OS: Linux", "CPUs: 8", "Display: x11", "Blocks: 95"]
    it "joins the footer with bars" $
      footerText ["a", "b", "c"] `shouldBe` "a | b | c"
    it "has an empty footer for no details" $
      footerText [] `shouldBe` ""
    it "reports the child nodes" $
      readyMessage 3 `shouldBe` "Tenpo is ready with 3 child nodes."
    it "numbers the echoes and rounds the frame rate" $
      echoMessage 2 59.6 `shouldBe` "Echo #2: Hello! hello... (60 fps)"

  describe "layout constants" $ do
    it "puts the heading at the top, as wide as the screen" $
      headingRect (Vector2 800 600) `shouldBe` Rect2 (Vector2 0 48) (Vector2 800 72)
    it "puts the footer at the bottom, as wide as the screen" $
      footerRect (Vector2 800 600) `shouldBe` Rect2 (Vector2 0 548) (Vector2 800 28)
    it "spells HELLO" $ word `shouldBe` "HELLO"
    it "echoes every 1.5 seconds" $ echoInterval `shouldBe` 1.5
