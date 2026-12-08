-- | Things which are to be freed some frames later.
module Simula.Wayland.Graveyard
  ( Graveyard,
    empty,
    bury,
    tick,
    contents,
  )
where

import Data.List (partition)

-- | The number of the current frame, and the things with the frame from which
-- they may be freed.
data Graveyard a = Graveyard Int [(Int, a)]

empty :: Graveyard a
empty = Graveyard 0 []

-- | Adds a thing which may be freed after the number of frames.
bury :: Int -> a -> Graveyard a -> Graveyard a
bury frames thing (Graveyard now buried) = Graveyard now ((now + frames, thing) : buried)

-- | Begins the next frame, and takes out what is due, the newest first.
tick :: Graveyard a -> (Graveyard a, [a])
tick (Graveyard before buried) = (Graveyard now later, map snd ready)
  where
    now = before + 1
    (ready, later) = partition ((<= now) . fst) buried

-- | Everything which is still buried, the newest first.
contents :: Graveyard a -> [a]
contents (Graveyard _ buried) = map snd buried
