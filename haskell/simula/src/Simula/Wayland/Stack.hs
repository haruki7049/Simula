-- | The decisions of the compositor about its input, independent of the engine
-- and of wlroots.
module Simula.Wayland.Stack
  ( PointerStep (..),
    pointerStep,
    Scroll (..),
    wheel,
    cooldownAfter,
  )
where

import Data.Maybe (isNothing)
import Godot.Enums.M (MouseButton (..))

-- | What the pointer does, given the window it was over and the one it is over.
data PointerStep
  = Entered
  | Moved
  | Left'
  | Stayed
  deriving (Eq, Show)

pointerStep :: (Eq a) => Maybe a -> Maybe a -> PointerStep
pointerStep before now = case now of
  Just window
    | before == Just window -> Moved
    | otherwise -> Entered
  Nothing
    | isNothing before -> Stayed
    | otherwise -> Left'

-- | A step of the wheel.
data Scroll = Scroll
  { scrollVertical :: Bool,
    -- | One step is 15 units
    scrollValue :: Double,
    scrollSteps :: Int
  }
  deriving (Eq, Show)

-- | The step which a mouse button of the engine stands for: the wheel up, down,
-- left and right.
wheel :: MouseButton -> Maybe Scroll
wheel button = case button of
  MouseButtonWheelUp -> Just (Scroll True (-15) (-1))
  MouseButtonWheelDown -> Just (Scroll True 15 1)
  MouseButtonWheelLeft -> Just (Scroll False (-15) (-1))
  MouseButtonWheelRight -> Just (Scroll False 15 1)
  _ -> Nothing

-- | The frames to wait after a copy which took the milliseconds, so that it
-- costs a quarter of a frame at most.
cooldownAfter :: Double -> Int
cooldownAfter milliseconds = max 0 (ceiling (milliseconds / 4) - 1)
