-- | The pure part of "Game": what to show, computed without the engine. It is
-- exported as a whole so that the tests can reach it.
module Game.Internal where

import Data.Int (Int64)
import Data.List (intercalate)
import Game.Font (Cell (..))
import Game.Font qualified as Font
import Godot.Core (Color (..), Rect2 (..), Vector2 (..))

-- | Where a block belongs in the word.
data Placement = Placement
  { column :: Int,
    home :: Vector2
  }
  deriving (Eq, Show)

-- | The time which has passed, in seconds.
newtype Clock = Clock
  { elapsed :: Double
  }
  deriving (Eq, Show)

-- Layout and texts ------------------------------------------------------------

word :: String
word = "HELLO"

backgroundColor, headingColor, footerColor :: Color
backgroundColor = Color 0.05 0.06 0.12 1
headingColor = Color 1 0.95 0.8 1
footerColor = Color 0.65 0.75 0.95 1

headingRect, footerRect :: Vector2 -> Rect2
headingRect (Vector2 width _) = Rect2 (Vector2 0 48) (Vector2 width 72)
footerRect (Vector2 width height) = Rect2 (Vector2 0 (height - 52)) (Vector2 width 28)

-- | One block for every lit pixel of the word, centered on the screen. Returns
-- the side of the blocks and their places.
layoutWord :: Vector2 -> String -> (Float, [Placement])
layoutWord (Vector2 width height) text = (pitch * 0.82, map place (Font.layout text))
  where
    pitch = min 34 (width * 0.8 / fromIntegral (Font.columns text))
    left = (width - pitch * fromIntegral (Font.columns text - 1)) / 2
    top = (height - pitch * fromIntegral (Font.rows - 1)) / 2
    place (Cell cell row) =
      Placement cell (Vector2 (left + pitch * fromIntegral cell) (top + pitch * fromIntegral row))

-- | The corners of a square with cut corners, centered on the origin.
blockOutline :: Float -> [Vector2]
blockOutline side =
  [ Vector2 (c - h) (-h),
    Vector2 (h - c) (-h),
    Vector2 h (c - h),
    Vector2 h (h - c),
    Vector2 (h - c) h,
    Vector2 (c - h) h,
    Vector2 (-h) (h - c),
    Vector2 (-h) (c - h)
  ]
  where
    h = side / 2
    c = side * 0.22

blockName :: Int -> String
blockName index = "Block" ++ show index

-- | In seconds: the blocks start column after column.
assemblyDelay :: Placement -> Double
assemblyDelay placement = 0.04 * fromIntegral (column placement)

describe :: String -> String -> Int64 -> String -> Int -> [String]
describe version osName cpus display blockCount =
  [ version,
    "OS: " ++ osName,
    "CPUs: " ++ show cpus,
    "Display: " ++ display,
    "Blocks: " ++ show blockCount
  ]

footerText :: [String] -> String
footerText = intercalate " | "

readyMessage :: Int64 -> String
readyMessage children = "Tenpo is ready with " ++ show children ++ " child nodes."

echoMessage :: Int -> Double -> String
echoMessage number fps =
  "Echo #" ++ show number ++ ": Hello! hello... (" ++ show (round fps :: Int) ++ " fps)"

-- Animation -------------------------------------------------------------------

-- | Seconds between two echo messages.
echoInterval :: Double
echoInterval = 1.5

-- | Advances the clock.
tick :: Double -> Clock -> Clock
tick delta (Clock before) = Clock (before + delta)

-- | How a block looks at a moment.
data Pose = Pose
  { poseColor :: Color,
    poseScale :: Float,
    -- | In radians
    poseRotation :: Double
  }
  deriving (Eq, Show)

-- | A wave running through the word: color, size and tilt of a block, depending
-- on its column.
blockPose :: Double -> Int -> Pose
blockPose now blockColumn =
  Pose
    { poseColor = fromHsv (fraction (now * 0.12 + x * 0.025)) 0.65 1 1,
      poseScale = realToFrac (lerp 0.75 1.1 ((wave + 1) / 2)),
      poseRotation = 0.25 * wave
    }
  where
    x = fromIntegral blockColumn
    wave = sin (now * 4 - x * 0.45)

-- | The scale and the color of the title.
titlePulse :: Double -> (Vector2, Color)
titlePulse now = (Vector2 scale scale, Color 1 1 1 (0.85 + 0.15 * pulse))
  where
    pulse = realToFrac (sin (now * 2))
    scale = 1 + 0.05 * pulse

-- Scenery ---------------------------------------------------------------------

data Shape
  = -- | Center, radius and color
    Ring Vector2 Double Color
  | Square Rect2 Color
  | -- | Both ends and color
    Segment Vector2 Vector2 Color
  | -- | Center and color
    Dot Vector2 Color
  deriving (Eq, Show)

-- | Rings and faded copies of the word spreading from the center, like echoes,
-- and a wave along the bottom. In the order of drawing.
scenery :: Double -> Vector2 -> Float -> [Placement] -> [Shape]
scenery now size side placements =
  rings now size
    ++ ghosts now size side placements
    ++ bottomWave now size

rings :: Double -> Vector2 -> [Shape]
rings now (Vector2 width height) = map ring [0 .. 3 :: Int]
  where
    center = Vector2 (width / 2) (height / 2)
    ring index =
      let phase = fraction (now * 0.3 + fromIntegral index / 4)
          radius = lerp 80 (realToFrac width * 0.55) phase
          alpha = 0.4 * (1 - realToFrac phase)
       in Ring center radius (Color 0.4 0.7 1 alpha)

ghosts :: Double -> Vector2 -> Float -> [Placement] -> [Shape]
ghosts now (Vector2 width height) blockSide placements = concatMap ghost [1 .. 3 :: Int]
  where
    (cx, cy) = (width / 2, height / 2)
    ghost generation =
      let phase = fraction (now * 0.7 - fromIntegral generation * 0.2)
          spread = 1 + 0.12 * fromIntegral generation + 0.08 * realToFrac phase
          side = blockSide * spread * 0.8
          color = Color 0.55 0.5 1 (0.16 / fromIntegral generation)
          square placement =
            let Vector2 x y = home placement
                corner =
                  Vector2 (cx + (x - cx) * spread - side / 2) (cy + (y - cy) * spread - side / 2)
             in Square (Rect2 corner (Vector2 side side)) color
       in map square placements

-- | A line made of segments, with a dot at every eighth point.
bottomWave :: Double -> Vector2 -> [Shape]
bottomWave now (Vector2 width height) = segments ++ dots
  where
    samples = 64 :: Int
    point i =
      let ratio = fromIntegral i / fromIntegral samples
          wave = sin (ratio * 18 - now * 5)
       in Vector2 (width * realToFrac ratio) (height - 92 + 14 * realToFrac wave)
    points = map point [0 .. samples]
    segments =
      [Segment from to (Color 0.4 0.9 0.8 0.7) | (from, to) <- zip points (drop 1 points)]
    dots =
      [Dot p (Color 1 0.8 0.4 0.9) | (i, p) <- zip [0 :: Int ..] points, i `mod` 8 == 0]

-- Math ------------------------------------------------------------------------

lerp :: Double -> Double -> Double -> Double
lerp from to weight = from + (to - from) * weight

-- | The fractional part, in the range from 0 to 1 for negative numbers too.
fraction :: Double -> Double
fraction x = x - fromIntegral (floor x :: Integer)

-- | A color from hue, saturation, value and alpha, each from 0 to 1. Computes in
-- single precision, as the engine does.
fromHsv :: Double -> Double -> Double -> Double -> Color
fromHsv hue saturation value alpha
  | s == 0 = color v v v
  | otherwise =
      case sector of
        0 -> color v t p
        1 -> color q v p
        2 -> color p v t
        3 -> color p q v
        4 -> color t p v
        _ -> color v p q
  where
    s = realToFrac saturation :: Float
    v = realToFrac value :: Float
    -- The position on the color wheel, from 0 to 6
    position = wrap (realToFrac hue * 6 :: Float)
    wrap h = h - 6 * fromIntegral (truncate (h / 6) :: Int)
    sector = floor position :: Int
    f = position - fromIntegral sector
    p = v * (1 - s)
    q = v * (1 - s * f)
    t = v * (1 - s * (1 - f))
    color r g b = Color r g b (realToFrac alpha)
