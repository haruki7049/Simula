-- | Which memory the images of the windows are put in. The CPU writes the pixels of a client
-- into them and the GPU samples them. Memory of the system, which is what the first type which
-- the CPU can reach usually is, makes the GPU read the pixels through the bus every frame;
-- memory of the GPU which the CPU can reach as well (a window of a few hundred MiB on the
-- cards without a resizable BAR) does not. So the second is asked for first, and the first is
-- what is left to fall back on when there is none, or there is no more of it.
module Simula.Wayland.MemoryChoice
  ( Property (..),
    candidateTypes,
    hostImagePreferences,
  )
where

import Data.Bits (shiftL, (.&.))
import Data.List (nub)
import Data.Word (Word32)

-- | The properties of a memory type which matter here.
data Property = DeviceLocal | HostVisible | HostCoherent
  deriving (Eq, Show)

-- | The memory types to try, in the order to try them in, given the types of the device (each
-- as its properties, in the order the device lists them), the mask of the types which the image
-- allows, and what is wanted, the best first. For every wish, the first type which the image
-- allows and which has everything wished for; a type which more than one wish names is there
-- once, at its best place.
candidateTypes :: [[Property]] -> Word32 -> [[Property]] -> [Word32]
candidateTypes types allowed wishes =
  nub
    [ index
    | wished <- wishes,
      (index, properties) <- zip [0 ..] (take 32 types),
      allowed .&. (1 `shiftL` fromIntegral index) /= 0,
      all (`elem` properties) wished
    ]

-- | What the images of windows wish for: memory of the GPU which the CPU can write if it is to be
-- had, and then memory which the CPU can reach.
hostImagePreferences :: Bool -> [[Property]]
hostImagePreferences preferDeviceLocal
  | preferDeviceLocal = [[DeviceLocal, HostVisible, HostCoherent], [HostVisible, HostCoherent]]
  | otherwise = [[HostVisible, HostCoherent]]
