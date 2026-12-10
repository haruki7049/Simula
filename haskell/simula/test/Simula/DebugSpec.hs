module Simula.DebugSpec (spec) where

import Simula.Debug
import Simula.DebugHead (Motion (..))
import Test.Hspec

spec :: Spec
spec = describe "parseDebug" $ do
  it "turns nothing on when the variable is not set" $
    parseDebug Nothing `shouldBe` (Debug False False Nothing, [])
  it "turns nothing on when it is empty" $
    parseDebug (Just "") `shouldBe` (Debug False False Nothing, [])
  it "turns the log of the keys on" $
    parseDebug (Just "keys") `shouldBe` (Debug True False Nothing, [])
  it "turns the log of what the compositor costs on" $
    parseDebug (Just "perf") `shouldBe` (Debug False True Nothing, [])
  it "turns a motion of the head on" $
    map (fst . parseDebug . Just) ["head-yaw", "head-pitch", "head-walk"]
      `shouldBe` [Debug False False (Just Yaw), Debug False False (Just Pitch), Debug False False (Just Walk)]
  it "takes names which are separated by commas" $
    parseDebug (Just "keys,head-yaw") `shouldBe` (Debug True False (Just Yaw), [])
  it "takes the names in any order" $
    parseDebug (Just "head-walk,keys") `shouldBe` (Debug True False (Just Walk), [])
  it "tells of a name which is not known, and takes the others" $ do
    let (debug, notes) = parseDebug (Just "keys,spin,head-yaw")
    debug `shouldBe` Debug True False (Just Yaw)
    length notes `shouldBe` 1
  it "does not know a motion without head-" $ do
    let (debug, notes) = parseDebug (Just "yaw")
    debug `shouldBe` Debug False False Nothing
    length notes `shouldBe` 1
  it "uses the first of more than one motion, and tells of the others" $ do
    let (debug, notes) = parseDebug (Just "head-pitch,head-yaw")
    debug `shouldBe` Debug False False (Just Pitch)
    length notes `shouldBe` 1
