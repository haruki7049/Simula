module Simula.Wayland.PerfSpec (spec) where

import Data.List (isInfixOf)
import Simula.Wayland.Perf
  ( Perf,
    Rts (Rts),
    describePerf,
    emptyPerf,
    noteFrame,
    noteImport,
    noteMemory,
    notePixelCopy,
    notePresent,
    noteRendered,
    noteRts,
    noteWindows,
    noteWork,
    perfNumbers,
    reportDue,
    restart,
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | A second of frames of 20 ms each, with some of the work of the compositor
second :: Perf
second = foldr ($) emptyPerf (replicate 50 (noteFrame 0.02))

spec :: Spec
spec = describe "Perf" $ do
  describe "reportDue" $ do
    it "is not due before there has been a second of frames" $
      reportDue (foldr ($) emptyPerf (replicate 49 (noteFrame 0.02))) `shouldBe` False
    it "is due once there has been a second" $
      reportDue second `shouldBe` True

  describe "describePerf" $ do
    it "tells the scale, the frames and the rate" $ do
      let line = describePerf 4 second
      line `shouldSatisfy` ("[PERF] scale 4, 1.0 s" `isInfixOf`)
      line `shouldSatisfy` ("frames 50 (avg 20.0 ms, worst 20.0 ms)" `isInfixOf`)
      line `shouldSatisfy` ("fps 50.0" `isInfixOf`)
    it "tells the slowest frame, not only the average" $ do
      let perf = noteFrame 0.05 (noteFrame 0.01 emptyPerf)
      describePerf 1 perf `shouldSatisfy` ("frames 2 (avg 30.0 ms, worst 50.0 ms)" `isInfixOf`)
    it "tells the copies, their time and the bytes they moved" $ do
      let perf = notePixelCopy 3 (2 * 1048576) (notePixelCopy 1 1048576 emptyPerf)
      describePerf 2 perf `shouldSatisfy` ("copies 2 (avg 2.0 ms, worst 3.0 ms), 3.0 MiB" `isInfixOf`)
    it "tells the work of the compositor and the frames of windows it showed" $ do
      let perf = notePresent 0.5 (noteWork 2 emptyPerf)
      describePerf 1 perf `shouldSatisfy` ("compositor 1 (avg 2.0 ms, worst 2.0 ms)" `isInfixOf`)
      describePerf 1 perf `shouldSatisfy` ("presents 1 (avg 0.5 ms, worst 0.5 ms)" `isInfixOf`)
    it "counts the DMA-BUFs which were shown without a copy" $
      describePerf 1 (noteImport (noteImport emptyPerf)) `shouldSatisfy` ("DMA-BUFs imported 2" `isInfixOf`)
    it "tells what the engine says of rendering, on the CPU and on the GPU" $ do
      let perf = noteRendered 1 9 (noteRendered 3 5 emptyPerf)
      describePerf 1 perf `shouldSatisfy` ("render cpu 2 (avg 2.0 ms, worst 3.0 ms), gpu 2 (avg 7.0 ms, worst 9.0 ms)" `isInfixOf`)
    it "tells the memory of the engine as it was last asked" $ do
      let perf = noteMemory (512 * 1048576) (64 * 1048576) (noteMemory 1 1 emptyPerf)
      describePerf 1 perf `shouldSatisfy` ("memory video 512.0 MiB, textures 64.0 MiB" `isInfixOf`)
    it "tells how many windows were shown, as numbers for a program" $
      lookup "windows" (perfNumbers (noteWindows 2 emptyPerf)) `shouldBe` Just 2
    it "has nothing to average when nothing happened" $ do
      let line = describePerf 1 emptyPerf
      line `shouldSatisfy` ("copies 0," `isInfixOf`)
      line `shouldSatisfy` ("presents 0;" `isInfixOf`)
      line `shouldSatisfy` ("fps 0.0" `isInfixOf`)

  describe "perfNumbers" $ do
    it "tells the frame which a hundredth of the frames are slower than" $ do
      let perf = foldr noteFrame emptyPerf (replicate 98 0.01 ++ [0.05, 0.09])
      lookup "frame_p99_ms" (perfNumbers perf) `shouldBe` Just 50
      lookup "frame_p95_ms" (perfNumbers perf) `shouldBe` Just 10
    it "tells 0 for the percentiles when there is no frame" $
      lookup "frame_p99_ms" (perfNumbers emptyPerf) `shouldBe` Just 0
    it "tells nothing of the collector when the runtime system does not count" $
      lookup "gc_ms" (perfNumbers second) `shouldBe` Nothing
    it "tells what the collector took and what was allocated since the start" $ do
      let perf = noteRts (Rts 5000000 7 (3 * 1048576)) (noteRts (Rts 1000000 5 1048576) emptyPerf)
      lookup "gc_ms" (perfNumbers perf) `shouldBe` Just 4
      lookup "gcs" (perfNumbers perf) `shouldBe` Just 2
      lookup "alloc_mib" (perfNumbers perf) `shouldBe` Just 2
    it "goes on from where the runtime system was when it starts again" $ do
      let perf = restart (noteRts (Rts 5000000 7 1048576) (noteRts (Rts 1000000 5 1048576) emptyPerf))
      lookup "gc_ms" (perfNumbers (noteRts (Rts 6000000 8 2097152) perf)) `shouldBe` Just 1
