module Simula.DebugSpec (spec) where

import Simula.Debug
  ( Debug
      ( debugBench,
        debugButton,
        debugCopyDmabuf,
        debugDeviceMemory,
        debugDirectUpload,
        debugHead,
        debugInjectKeys,
        debugKeys,
        debugPerf,
        debugSmoke
      ),
    entries,
    entryValue,
    noDebug,
    parseDebug,
  )
import Simula.DebugHead (Motion (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
  describe "parseDebug" $ do
    it "turns nothing on when the variable is not set" $
      parseDebug Nothing `shouldBe` (noDebug, [])
    it "turns nothing on when it is empty" $
      parseDebug (Just "") `shouldBe` (noDebug, [])
    it "turns the log of the keys on" $
      parseDebug (Just "keys") `shouldBe` (noDebug {debugKeys = True}, [])
    it "turns the log of what the compositor costs on" $
      parseDebug (Just "perf") `shouldBe` (noDebug {debugPerf = True}, [])
    it "reads the times at which the button is pressed and let go of" $ do
      parseDebug (Just "button=1.5+4") `shouldBe` (noDebug {debugButton = Just (1500, 4000)}, [])
      parseDebug (Just "button=0+1") `shouldBe` (noDebug {debugButton = Just (0, 1000)}, [])
    it "tells of times for the button which are not in order, or not numbers" $
      map (null . snd . parseDebug . Just) ["button=4+1", "button=2+2", "button=x+3", "button=3", "button"] `shouldBe` replicate 5 False
    it "turns a motion of the head on" $
      map (debugHead . fst . parseDebug . Just) ["head-yaw", "head-pitch", "head-walk"]
        `shouldBe` [Just Yaw, Just Pitch, Just Walk]
    it "takes the file of inject-keys" $
      parseDebug (Just "keys,inject-keys=/tmp/keys.txt") `shouldBe` (noDebug {debugKeys = True, debugInjectKeys = Just "/tmp/keys.txt"}, [])
    it "tells of inject-keys without a file" $
      snd (parseDebug (Just "inject-keys")) `shouldSatisfy` (not . null)
    it "takes entries which are separated by commas" $
      parseDebug (Just "keys,head-yaw") `shouldBe` (noDebug {debugKeys = True, debugHead = Just Yaw}, [])
    it "takes the entries in any order" $
      parseDebug (Just "head-walk,keys") `shouldBe` (noDebug {debugKeys = True, debugHead = Just Walk}, [])
    it "tells of a name which is not known, and takes the others" $ do
      let (debug, notes) = parseDebug (Just "keys,spin,head-yaw")
      debug `shouldBe` noDebug {debugKeys = True, debugHead = Just Yaw}
      length notes `shouldBe` 1
    it "does not know a motion without head-" $ do
      let (debug, notes) = parseDebug (Just "yaw")
      debug `shouldBe` noDebug
      length notes `shouldBe` 1
    it "uses the first of more than one motion, and tells of the others" $ do
      let (debug, notes) = parseDebug (Just "head-pitch,head-yaw")
      debug `shouldBe` noDebug {debugHead = Just Pitch}
      length notes `shouldBe` 1
    it "takes the entries which have a value" $
      parseDebug (Just "dmabuf=copy,upload=direct,memory=device")
        `shouldBe` (noDebug {debugCopyDmabuf = True, debugDirectUpload = True, debugDeviceMemory = True}, [])
    it "turns the smoke test and the benchmark on" $
      parseDebug (Just "smoke,bench") `shouldBe` (noDebug {debugSmoke = True, debugBench = True}, [])
    it "tells of a value which is not known" $ do
      let (debug, notes) = parseDebug (Just "dmabuf=import,upload=yes")
      debug `shouldBe` noDebug
      length notes `shouldBe` 2
    it "tells of a value which a name does not take, and of a name which needs one" $ do
      let (debug, notes) = parseDebug (Just "keys=1,dmabuf")
      debug `shouldBe` noDebug
      length notes `shouldBe` 2
    it "takes the names for the driver of the benchmark without a word" $
      parseDebug (Just "bench,bench-scales=1+2,bench-xr=off,bench-vsync=off,bench-project=../x")
        `shouldBe` (noDebug {debugBench = True}, [])
    it "does not take a name of the driver without a value" $
      length (snd (parseDebug (Just "bench-scales"))) `shouldBe` 1

  describe "entries" $ do
    it "splits at the first equal sign, and leaves empty entries out" $
      entries (Just "a,,b=c=d,e=") `shouldBe` [("a", Nothing), ("b", Just "c=d"), ("e", Just "")]
    it "has none without a value" $
      entries Nothing `shouldBe` []

  describe "entryValue" $ do
    it "gives the value of the first entry with the name" $
      entryValue "bench-scales" (Just "perf,bench-scales=1+2,bench-scales=4") `shouldBe` Just "1+2"
    it "gives nothing for an entry without a value, or without the entry" $ do
      entryValue "bench" (Just "bench") `shouldBe` Nothing
      entryValue "bench-xr" (Just "perf") `shouldBe` Nothing
      entryValue "bench-xr" Nothing `shouldBe` Nothing
