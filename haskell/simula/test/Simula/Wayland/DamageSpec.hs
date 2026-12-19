module Simula.Wayland.DamageSpec (spec) where

import Simula.Wayland.Damage
  ( Damage,
    damage,
    due,
    fresh,
    written,
  )
import Test.Hspec (Spec, it, shouldBe)
import Wlroots.Buffer (Box (..))

whole :: Box
whole = Box 0 0 100 100

-- | A ring of three images which all show the latest frame.
clean :: Damage
clean = iterate written (fresh 3 whole) !! 3

spec :: Spec
spec = do
  it "lacks everything at first, one image after another" $ do
    due (fresh 3 whole) `shouldBe` Just (0, whole)
    due (written (fresh 3 whole)) `shouldBe` Just (1, whole)

  it "lacks nothing once every image has been written" $
    due clean `shouldBe` Nothing

  it "gives every image the damage, joined" $ do
    let hit = damage (Box 50 60 5 5) (damage (Box 10 10 5 5) clean)
    due hit `shouldBe` Just (0, Box 10 10 45 55)
    due (written hit) `shouldBe` Just (1, Box 10 10 45 55)
