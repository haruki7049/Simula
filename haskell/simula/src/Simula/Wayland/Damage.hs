-- | Which parts of the images of a ring lack the latest frame of a client.
module Simula.Wayland.Damage
  ( Damage,
    fresh,
    damage,
    due,
    written,
  )
where

import Wlroots.Buffer (Box (..))

-- | What an image lacks to show the latest frame of the client.
data Pending = Clean | Dirty Box
  deriving (Eq, Show)

-- | The state of the images of a ring.
data Damage = Damage
  { -- | The image which is written next
    next :: Int,
    pending :: [Pending]
  }
  deriving (Eq, Show)

-- | The given number of images, all of them lacking the box.
fresh :: Int -> Box -> Damage
fresh count box = Damage 0 (replicate count (Dirty box))

-- | Notes that the client has changed the box. Every image lacks it now.
damage :: Box -> Damage -> Damage
damage box ring = ring {pending = map add (pending ring)}
  where
    add Clean = Dirty box
    add (Dirty old) = Dirty (old `union` box)

-- | The number of the next image and the box which has to be copied into it.
-- Nothing if the image lacks nothing.
due :: Damage -> Maybe (Int, Box)
due ring = case drop (next ring) (pending ring) of
  Dirty box : _ -> Just (next ring, box)
  _ -> Nothing

-- | Notes that the next image has been brought up to date.
written :: Damage -> Damage
written ring =
  Damage
    ((next ring + 1) `mod` length (pending ring))
    [if number == next ring then Clean else p | (number, p) <- zip [0 ..] (pending ring)]

-- | The box which holds both.
union :: Box -> Box -> Box
union (Box x1 y1 w1 h1) (Box x2 y2 w2 h2) = Box left top (right - left) (bottom - top)
  where
    left = min x1 x2
    top = min y1 y2
    right = max (x1 + w1) (x2 + w2)
    bottom = max (y1 + h1) (y2 + h2)
