-- | The rules of the windows in the room, without the engine: how big a window
-- is, where a new one appears, and which ones are open.
module Simula.Window
  ( -- * Size
    pixelWidth,
    pixelHeight,
    pixelsPerMeter,
    quadSize,

    -- * Placement
    spawnDistance,
    placeAhead,
    forwardOf,

    -- * Registry
    Registry,
    emptyRegistry,
    openWindows,
    spawn,
    closeLast,
    windowName,

    -- * Dummy content
    Tile (..),
    checkerTiles,
  )
where

import Godot.Types (Vector3 (..))

-- Size ------------------------------------------------------------------------

-- | The size of the viewport of a window in pixels
pixelWidth, pixelHeight :: Int
pixelWidth = 1280
pixelHeight = 720

-- | How many pixels of a window make one meter in the room
pixelsPerMeter :: Float
pixelsPerMeter = 1000

-- | The size in meters of the quad which shows a viewport of the given size
quadSize :: Int -> Int -> Float -> (Float, Float)
quadSize width height perMeter = (fromIntegral width / perMeter, fromIntegral height / perMeter)

-- Placement -------------------------------------------------------------------

-- | How far in front of the player a new window appears, in meters
spawnDistance :: Float
spawnDistance = 1.5

-- | Where a new window goes and how it is turned, given the position of the
-- camera, the direction it looks in and the distance.
--
-- The window is at the height of the eyes. It stands upright whichever way the
-- camera is tilted, and its front faces the camera. The rotation is the angle
-- around the vertical axis, which turns the front of a quad (its +Z side) to
-- the player.
--
-- A camera which looks straight up or down has no horizontal direction; the
-- window then goes in front of the player's feet, facing the -Z direction.
placeAhead :: Vector3 -> Vector3 -> Float -> (Vector3, Float)
placeAhead (Vector3 px py pz) (Vector3 fx _ fz) distance = (Vector3 (px + dx * distance) py (pz + dz * distance), atan2 (negate dx) (negate dz))
  where
    len = sqrt (fx * fx + fz * fz)
    (dx, dz)
      | len < 1.0e-6 = (0, -1)
      | otherwise = (fx / len, fz / len)

-- | The direction a camera looks in, given the three rows of its basis.
--
-- The camera looks along -Z of its own axes, and the Z axis is the third
-- column of the matrix. The engine hands over the matrix by rows, so the axis is
-- made of the Z components of the rows.
forwardOf :: Vector3 -> Vector3 -> Vector3 -> Vector3
forwardOf (Vector3 _ _ xz) (Vector3 _ _ yz) (Vector3 _ _ zz) = Vector3 (negate xz) (negate yz) (negate zz)

-- Registry --------------------------------------------------------------------

-- | The windows which are open, and the number of the next one.
data Registry = Registry
  { nextNumber :: Int,
    -- | The newest window comes first.
    open :: [Int]
  }
  deriving (Eq, Show)

emptyRegistry :: Registry
emptyRegistry = Registry 1 []

-- | The numbers of the open windows, the oldest first
openWindows :: Registry -> [Int]
openWindows = reverse . open

-- | Opens a window. A number is never used twice, also after a window has been
-- closed.
spawn :: Registry -> (Int, Registry)
spawn (Registry number windows) = (number, Registry (number + 1) (number : windows))

-- | Closes the newest window, if there is one.
closeLast :: Registry -> (Maybe Int, Registry)
closeLast registry = case open registry of
  [] -> (Nothing, registry)
  newest : older -> (Just newest, registry {open = older})

-- | The name of the node of a window
windowName :: Int -> String
windowName number = "Window" ++ show number

-- Dummy content ---------------------------------------------------------------

-- | A square of the checkerboard, counted from the top left corner.
data Tile = Tile
  { tileColumn :: Int,
    tileRow :: Int,
    tileDark :: Bool
  }
  deriving (Eq, Show)

-- | The squares of a checkerboard of the given number of columns and rows. The
-- top left one is light.
checkerTiles :: Int -> Int -> [Tile]
checkerTiles columns rows =
  [Tile column row (odd (column + row)) | row <- [0 .. rows - 1], column <- [0 .. columns - 1]]
