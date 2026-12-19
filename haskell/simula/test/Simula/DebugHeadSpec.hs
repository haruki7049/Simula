module Simula.DebugHeadSpec (spec) where

import Godot.Types (Vector3 (..))
import Simula.DebugHead
  ( Motion (Pitch, Walk, Yaw),
    parseMotion,
    period,
    poseAt,
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

near :: Float -> Float -> Bool
near a b = abs (a - b) < 1.0e-4

spec :: Spec
spec = do
  describe "parseMotion" $ do
    it "knows the three motions" $
      map parseMotion ["yaw", "pitch", "walk"] `shouldBe` [Just Yaw, Just Pitch, Just Walk]
    it "does not know another name" $
      parseMotion "spin" `shouldBe` Nothing

  describe "poseAt" $ do
    it "starts at the origin, looking straight ahead" $
      mapM_ (\m -> let (Vector3 x y z, yaw, pitch) = poseAt m 0 in (x, y, z, yaw, pitch) `shouldBe` (0, 0, 0, 0, 0)) [Yaw, Pitch, Walk]
    it "turns 40 degrees at a quarter of the period, and only the yaw" $ do
      let (Vector3 x y z, yaw, pitch) = poseAt Yaw (period / 4)
      yaw `shouldSatisfy` near (40 * pi / 180)
      (x, y, z, pitch) `shouldSatisfy` (\(a, b, c, d) -> near a 0 && near b 0 && near c 0 && near d 0)
    it "looks 25 degrees down at three quarters of the period, and only the pitch" $ do
      let (_, yaw, pitch) = poseAt Pitch (3 * period / 4)
      pitch `shouldSatisfy` near (negate (25 * pi / 180))
      yaw `shouldSatisfy` near 0
    it "walks 0.6 meters to the side at a quarter of the period" $ do
      let (Vector3 x y z, yaw, pitch) = poseAt Walk (period / 4)
      x `shouldSatisfy` near 0.6
      (y, z, yaw, pitch) `shouldSatisfy` (\(a, b, c, d) -> near a 0 && near b 0 && near c 0 && near d 0)
    it "comes back after a period" $ do
      let (_, yaw, _) = poseAt Yaw (period + period / 4)
      yaw `shouldSatisfy` near (40 * pi / 180)
