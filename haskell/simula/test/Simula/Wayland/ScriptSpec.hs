module Simula.Wayland.ScriptSpec (spec) where

import Simula.Wayland.Script (Script (..), begin, due, fromButton)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "fromButton" $ do
    it "presses the button, and lets go of it after" $
      fromButton (Just (1500, 5500)) `shouldBe` Script [(1500, True), (5500, False)] Nothing
    it "has nothing to do without the entry" $
      fromButton Nothing `shouldBe` Script [] Nothing

  describe "begin" $ do
    let script = fromButton (Just (1500, 5500))
    it "counts the times from the first moment the pointer is over a window" $
      begin 700 True script `shouldBe` script {scriptBase = Just 700}
    it "waits while the pointer is over none" $
      begin 700 False script `shouldBe` script
    it "keeps the start once it has been made" $
      begin 900 True (script {scriptBase = Just 700}) `shouldBe` script {scriptBase = Just 700}
    it "has no start when there is nothing to do" $
      begin 700 True (fromButton Nothing) `shouldBe` fromButton Nothing

  describe "due" $ do
    let started = Script [(1500, True), (5500, False)] (Just 700)
    it "does nothing before the pointer has entered a window" $
      due 99999 (fromButton (Just (1500, 5500))) `shouldBe` Nothing
    it "does nothing before the time of the next thing" $
      due 2199 started `shouldBe` Nothing
    it "presses the button at its time, counted from the start" $
      due 2200 started `shouldBe` Just (True, Script [(5500, False)] (Just 700))
    it "lets go of the button after it, once its time has come" $
      due 6200 (Script [(5500, False)] (Just 700)) `shouldBe` Just (False, Script [] (Just 700))
    it "has nothing left to do at the end" $
      due 99999 (Script [] (Just 700)) `shouldBe` Nothing
