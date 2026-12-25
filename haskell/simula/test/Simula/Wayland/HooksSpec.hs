module Simula.Wayland.HooksSpec (spec) where

import Simula.Wayland.Hooks (hook, unhook)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "hook" $
    it "puts a thing which is heard of first" $
      hook (2 :: Int) "bc" (hook 1 "a" []) `shouldBe` [(2, "bc"), (1, "a")]

  describe "unhook" $ do
    let hooks = hook (2 :: Int) "bc" (hook 1 "a" [])
    it "gives what was listened to on the thing, and the others without it" $
      unhook 2 hooks `shouldBe` ([(1, "a")], "bc")
    it "gives nothing for a thing which is not there, and keeps the rest" $
      unhook 3 hooks `shouldBe` (hooks, "")
    it "gives everything which was listened to on a thing heard of twice" $
      unhook 1 (hook 1 "z" hooks) `shouldBe` ([(2, "bc")], "za")
