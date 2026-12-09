-- | A head which moves by itself, for watching what follows the head without a
-- headset: with @head-yaw@, @head-pitch@ or @head-walk@ in @SIMULA_DEBUG@ (see "Simula.Debug"), the camera of the desktop window moves in
-- a fixed way. It is only for debugging, and does nothing while a headset runs.
module Simula.DebugHead
  ( Motion (..),
    parseMotion,
    period,
    poseAt,
  )
where

import Godot.Types (Vector3 (..))

-- | How the head moves.
data Motion
  = -- | Turns to the left and to the right
    Yaw
  | -- | Looks up and down
    Pitch
  | -- | Walks to the left and to the right
    Walk
  deriving (Eq, Show)

-- | The motion which a name names: @yaw@, @pitch@ or @walk@.
parseMotion :: String -> Maybe Motion
parseMotion name = case name of
  "yaw" -> Just Yaw
  "pitch" -> Just Pitch
  "walk" -> Just Walk
  _ -> Nothing

-- | The seconds which one swing takes.
period :: Double
period = 6

-- | Where the head is, and how it is turned, a number of seconds after the start:
-- the position, the yaw and the pitch, the angles in radians (positive to the left,
-- and upward). It starts at the origin, looking straight ahead, and swings
-- like a sine: 40 degrees of yaw, 25 degrees of pitch, 0.6 meters of walk.
poseAt :: Motion -> Double -> (Vector3, Float, Float)
poseAt motion seconds = case motion of
  Yaw -> (Vector3 0 0 0, realToFrac swing * degrees 40, 0)
  Pitch -> (Vector3 0 0 0, 0, realToFrac swing * degrees 25)
  Walk -> (Vector3 (realToFrac swing * 0.6) 0 0, 0, 0)
  where
    swing = sin (2 * pi * seconds / period)
    degrees :: Float -> Float
    degrees d = d * pi / 180
