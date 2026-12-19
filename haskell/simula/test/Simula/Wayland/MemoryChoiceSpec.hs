module Simula.Wayland.MemoryChoiceSpec (spec) where

import Simula.Wayland.MemoryChoice
  ( Property (..),
    candidateTypes,
    hostImagePreferences,
  )
import Test.Hspec (Spec, describe, it, shouldBe)

-- | The memory types of a card with a window of its memory which the CPU can reach, as RADV lists
-- them: two of the GPU, the system, the window of the GPU, the system which is cached.
withWindow :: [[Property]]
withWindow =
  [ [DeviceLocal],
    [DeviceLocal],
    [HostVisible, HostCoherent],
    [DeviceLocal, HostVisible, HostCoherent],
    [HostVisible, HostCoherent]
  ]

-- | A card which has none: the system and the GPU only
withoutWindow :: [[Property]]
withoutWindow = [[DeviceLocal], [HostVisible, HostCoherent]]

everything :: Word
everything = 0xffffffff

spec :: Spec
spec = describe "MemoryChoice" $ do
  describe "candidateTypes" $ do
    it "tries the memory of the GPU which the CPU can write first, then the system's" $
      candidateTypes withWindow (fromIntegral everything) (hostImagePreferences True) `shouldBe` [3, 2, 4]
    it "only wants the memory of the system when the GPU's is not preferred" $
      candidateTypes withWindow (fromIntegral everything) (hostImagePreferences False) `shouldBe` [2, 3, 4]
    it "is the system's memory only, where the GPU has no window of it" $
      candidateTypes withoutWindow (fromIntegral everything) (hostImagePreferences True) `shouldBe` [1]
    it "leaves out the types which the image does not allow" $
      -- the window of the GPU (type 3) is not allowed: bit 3 is off
      candidateTypes withWindow 0x17 (hostImagePreferences True) `shouldBe` [2, 4]
    it "has nothing when no type has what is wished for" $
      candidateTypes [[DeviceLocal]] (fromIntegral everything) (hostImagePreferences True) `shouldBe` []
    it "names a type once, at its best place" $
      candidateTypes withWindow (fromIntegral everything) [[HostVisible], [HostVisible, HostCoherent]] `shouldBe` [2, 3, 4]
    it "ignores the types after the thirty-second" $
      candidateTypes (replicate 40 [HostVisible, HostCoherent]) (fromIntegral everything) (hostImagePreferences False) `shouldBe` [0 .. 31]

  describe "hostImagePreferences" $ do
    it "wishes for the GPU's memory first, and falls back on the system's" $
      hostImagePreferences True `shouldBe` [[DeviceLocal, HostVisible, HostCoherent], [HostVisible, HostCoherent]]
    it "wishes for the system's memory only" $
      hostImagePreferences False `shouldBe` [[HostVisible, HostCoherent]]
