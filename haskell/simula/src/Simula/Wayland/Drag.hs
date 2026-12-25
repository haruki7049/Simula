-- | When a drag of a client is over. The seat knows whether a drag goes on; the compositor has to
-- know that it was going on when it last looked, as what it does when a drag ends (the window under
-- the pointer is told the pointer is in it once more, and the icon goes) is done once.
module Simula.Wayland.Drag
  ( dragEnded,
  )
where

-- | Whether a drag has just ended, given whether the compositor took one to be going on when it
-- last looked, and whether the seat has one going on now.
dragEnded :: Bool -> Bool -> Bool
dragEnded was going = was && not going
