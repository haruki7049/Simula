module Simula.Wayland.DragSpec (spec) where

import Simula.Wayland.Drag (dragEnded)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "dragEnded" $ do
  it "ends when the compositor took the drag to go on and the seat has none" $
    dragEnded True False `shouldBe` True
  it "does not end while the seat has it going on" $
    dragEnded True True `shouldBe` False
  it "does not end what was not going on, and so does it once" $ do
    dragEnded False False `shouldBe` False
    dragEnded False True `shouldBe` False
