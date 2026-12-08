module Simula.Wayland.StackSpec (spec) where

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
