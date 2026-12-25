module Simula.Wayland.InjectSpec (spec) where

import Simula.Wayland.Inject (fresh, parseKeys)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "parseKeys" $ do
    it "reads a code and 1 as a key going down, and 0 as one going up" $
      parseKeys "125 1\n25 0\n" `shouldBe` [(125, True), (25, False)]
    it "leaves out the lines which are not a code and 0 or 1" $
      parseKeys "125 2\nhello\n\n25\n28 1 1\n-3 1\n30 1\n" `shouldBe` [(30, True)]

  describe "fresh" $ do
    it "gives every whole line the first time" $
      fresh 0 "125 1\n25 1\n" `shouldBe` ([(125, True), (25, True)], 2)
    it "gives only the lines which were not given" $
      fresh 2 "125 1\n25 1\n25 0\n125 0\n" `shouldBe` ([(25, False), (125, False)], 4)
    it "waits for the end of a line which is being written" $
      fresh 1 "125 1\n25 1\n28 " `shouldBe` ([(25, True)], 2)
    it "gives nothing when nothing was added" $
      fresh 2 "125 1\n25 1\n" `shouldBe` ([], 2)
