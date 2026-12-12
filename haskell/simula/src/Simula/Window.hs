-- | The rules of the windows in the room, without the engine: how big a window
-- is, where a new one appears, and where a ray from the mouse hits one.
module Simula.Window
  ( -- * Size
    pixelsPerMeter,
    quadSize,
    logicalSize,
    surfaceUnits,
    outputPixels,

    -- * Placement
    spawnDistance,
    placeAhead,
    forwardOf,
    spreadAngle,
    turnAround,

    -- * Following the head
    viewHeight,
    viewWidth,
    facingHead,
    headAxes,
    followRate,
    approach,
    approachAngle,

    -- * Moving and scaling
    initialSize,
    scaledBy,
    requestedSize,
    displayScale,
    grabOffset,
    grabbedPose,

    -- * Surfaces on a window
    childCenter,
    layerDepth,

    -- * Pointing
    Frame (..),
    frameOfRows,
    scaleOfFrame,
    unscaled,
    rayHit,
  )
where

import Data.Maybe (fromMaybe)
import Godot.Types (Vector3 (..))

-- Size ------------------------------------------------------------------------

-- | How many pixels of a window make one meter in the room
pixelsPerMeter :: Float
pixelsPerMeter = 1000

-- | The size in meters of the quad which shows a window of the given size in
-- pixels
quadSize :: Int -> Int -> Float -> (Float, Float)
quadSize width height perMeter = (fromIntegral width / perMeter, fromIntegral height / perMeter)

-- | The size of a surface in its own units, which is what a client means by the size
-- of its window and what it is told positions in, given the scale of its buffer
-- (@wl_surface.set_buffer_scale@) and the size of the buffer in pixels. A buffer at a
-- scale of 2 has two pixels for every unit, so a window which is drawn sharper is not
-- larger. A scale which is below 1 is taken as 1, and a surface is at least a unit
-- wide and high.
--
-- Everything which is put in the room or pointed at goes by this size; only the
-- images, which hold the pixels, go by the size of the buffer.
logicalSize :: Int -> (Int, Int) -> (Int, Int)
logicalSize scale (width, height) = (units width, units height)
  where
    per = max 1 scale
    units pixels = max 1 (pixels `div` per)

-- | The size of a surface in its own units, given the size which wlroots works it out to be (the
-- size of its buffer divided by the scale of the buffer, or the size a client gives it with
-- @wp_viewport@, which is what a client which draws with a GPU does for what it puts on a window),
-- the scale of the buffer and the size of the buffer in pixels. wlroots tells nothing, which is a
-- size which is not a whole unit wide and high, for a surface which has no buffer yet: the size is
-- then worked out from the buffer.
surfaceUnits :: Maybe (Int, Int) -> Int -> (Int, Int) -> (Int, Int)
surfaceUnits (Just (width, height)) _ _ | width >= 1 && height >= 1 = (width, height)
surfaceUnits _ scale size = logicalSize scale size

-- | The size in pixels of an output whose size in units is given, at the scale: the
-- clients draw that many more pixels for every unit, and the output has as many
-- units as it had, so that what they put in it (a window as large as the screen, a bar
-- as wide as it) is as large in the room.
outputPixels :: Int -> (Int, Int) -> (Int, Int)
outputPixels scale (width, height) = (width * per, height * per)
  where
    per = max 1 scale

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

-- | How far a window is turned away from straight ahead, so that the windows
-- which are open together do not hide each other: the first is ahead, the next
-- ones go to the left and to the right by turns, a little further each time.
-- The angle is in radians, positive to the left. After nine windows the places
-- are used again.
spreadAngle :: Int -> Float
spreadAngle number = side * fromIntegral steps * (12 * pi / 180)
  where
    slot = number `mod` 9
    steps = (slot + 1) `div` 2 :: Int
    side = if odd slot then 1 else -1

-- | Turns a direction around the vertical axis by the angle, which is positive
-- to the left, as seen from above with -Z ahead.
turnAround :: Float -> Vector3 -> Vector3
turnAround angle (Vector3 x y z) = Vector3 (x * c + z * s) y (z * c - x * s)
  where
    c = cos angle
    s = sin angle

-- Following the head ------------------------------------------------------------

-- | The height in pixels of the view in which the layer surfaces which follow the head
-- are placed by their anchors, given the angle in degrees from the center of the view
-- to its top and to its bottom, at the distance of the windows. An angle which is
-- not between 1 and 80 degrees is taken to be the nearest of the two.
viewHeight :: Float -> Int
viewHeight degrees = round (2 * spawnDistance * tan (clamped * pi / 180) * pixelsPerMeter)
  where
    clamped = max 1 (min 80 degrees)

-- | The width in pixels of the view of the layer surfaces which follow the head,
-- given the angle in degrees from the center of the view to its left side and to its
-- right side, at the distance of the windows. A surface which is anchored to both
-- sides is as wide as this. The angle is held between 1 and 80 degrees, as that of
-- 'viewHeight' is.
viewWidth :: Float -> Int
viewWidth = viewHeight

-- | Where a window which follows the head goes, given the position of the camera
-- and the direction it looks in: straight ahead of it, at the distance, and turned
-- to face it, as the camera is turned but without the roll, so that the window does
-- not lean when the head does. The result is the position, the yaw and the pitch, the
-- angles in radians (positive to the left, and upward).
--
-- A camera which looks straight up or down has no yaw; it is then 0.
facingHead :: Vector3 -> Vector3 -> Float -> (Vector3, Float, Float)
facingHead (Vector3 px py pz) (Vector3 fx fy fz) distance = (Vector3 (px + ux * distance) (py + uy * distance) (pz + uz * distance), yaw, pitch)
  where
    len = sqrt (fx * fx + fy * fy + fz * fz)
    (ux, uy, uz)
      | len < 1.0e-6 = (0, 0, -1)
      | otherwise = (fx / len, fy / len, fz / len)
    pitch = asin (max (-1) (min 1 uy))
    horizontal = sqrt (ux * ux + uz * uz)
    yaw
      | horizontal < 1.0e-6 = 0
      | otherwise = atan2 (negate ux) (negate uz)

-- | The directions to the right and upward of a window which is turned by the yaw
-- and the pitch (see 'facingHead'), as the player sees it: the layer surfaces are
-- moved along these to go where their anchors say.
headAxes :: Float -> Float -> (Vector3, Vector3)
headAxes yaw pitch =
  ( Vector3 (cos yaw) 0 (negate (sin yaw)),
    Vector3 (sin pitch * sin yaw) (cos pitch) (sin pitch * cos yaw)
  )

-- | How fast a window which follows the head catches up, per second. The window
-- covers 1 - 1/e of the distance to the head in 1/rate seconds, so the small
-- tremors of the head are not passed on.
followRate :: Float
followRate = 4

-- | Moves a value toward its target, exponentially: the share of the distance
-- which is covered depends on the time that has passed and not on the frame rate.
approach :: Float -> Float -> Float -> Float -> Float
approach rate delta current target = current + (target - current) * (1 - exp (negate rate * delta))

-- | The same for an angle, along the shorter way around.
approachAngle :: Float -> Float -> Float -> Float -> Float
approachAngle rate delta current target = current + wrapped * (1 - exp (negate rate * delta))
  where
    gap = target - current
    wrapped = gap - 2 * pi * fromIntegral (round (gap / (2 * pi)) :: Int)

-- Moving and scaling ------------------------------------------------------------

-- | The size to answer the first commit of a window with, in the units of its surface: the
-- one which the configuration names, or 0 by 0, which lets the client choose its size.
initialSize :: Maybe (Int, Int) -> (Int, Int)
initialSize = fromMaybe (0, 0)

-- | The zoom of a window after the number of steps (positive to enlarge): every step
-- is a tenth larger, or smaller by as much. The zoom is held between a quarter and
-- four times the size of the window at the start.
scaledBy :: Int -> Float -> Float
scaledBy steps scale = max 0.25 (min 4 (scale * 1.1 ^^ steps))

-- | The size in pixels to ask a client for, given the size of its window at the start
-- and the zoom.
requestedSize :: (Int, Int) -> Float -> (Int, Int)
requestedSize (width, height) zoom = (scaled width, scaled height)
  where
    scaled pixels = max 1 (round (fromIntegral pixels * zoom))

-- | The scale to show a window at, given the zoom, the size which the client was asked
-- for and the size its window has now. A client which has done as it was asked has the
-- size it was asked for, and the window is shown as it is: it has more pixels, and is
-- larger in the room by as much. A client which has not is shown as much larger as it
-- was asked to be, with the pixels it has. Without a zoom the window is shown as it
-- is, whatever its size, as the client may resize it by itself.
displayScale :: Float -> (Int, Int) -> (Int, Int) -> Float
displayScale zoom (askedWidth, _) (width, _)
  | abs (zoom - 1) < 1.0e-3 || width <= 0 = 1
  | otherwise = fromIntegral askedWidth / fromIntegral width

-- | Where the center of a window is, seen from the point of it which the mouse holds:
-- how far to its right and how far upward, in meters. It is given the size of the
-- window in pixels, the position of that point in pixels from the top left corner,
-- and the scale of the window.
grabOffset :: (Int, Int) -> (Double, Double) -> Float -> (Float, Float)
grabOffset (width, height) (x, y) scale =
  ( (fromIntegral width / 2 - realToFrac x) / pixelsPerMeter * scale,
    (realToFrac y - fromIntegral height / 2) / pixelsPerMeter * scale
  )

-- | Where a window which is held goes, given the origin of the ray of the mouse, its
-- direction, how far along it the window was held and the offset of its center from
-- the point which is held (see 'grabOffset'). The window is turned to face the
-- player, as a window which follows the head is (see 'facingHead'), so it is
-- carried around the player at the same distance. The result is the position, the
-- yaw and the pitch.
grabbedPose :: Vector3 -> Vector3 -> Float -> (Float, Float) -> (Vector3, Float, Float)
grabbedPose origin direction distance (right, up) = (Vector3 (hx + rx * right + ux * up) (hy + ry * right + uy * up) (hz + rz * right + uz * up), yaw, pitch)
  where
    (Vector3 hx hy hz, yaw, pitch) = facingHead origin direction distance
    (Vector3 rx ry rz, Vector3 ux uy uz) = headAxes yaw pitch

-- Surfaces on a window ----------------------------------------------------------

-- | Where the center of a surface which sits on another one goes, in meters, in
-- the coordinates of the quad it sits on: the center of that quad is the origin,
-- X goes to the right and Y goes up. It is given the size in pixels of the quad it
-- sits on, the position of its own top left corner in pixels from the top left
-- corner of that (as clients say it, with Y going down), its own size in pixels and
-- how many pixels make a meter.
childCenter :: (Int, Int) -> (Double, Double) -> (Int, Int) -> Float -> (Float, Float)
childCenter (parentWidth, parentHeight) (offsetX, offsetY) (width, height) perMeter =
  ( (realToFrac offsetX + (fromIntegral width - fromIntegral parentWidth) / 2) / perMeter,
    (negate (realToFrac offsetY) + (fromIntegral parentHeight - fromIntegral height) / 2) / perMeter
  )

-- | How far in front of the quad it sits on a surface goes, in meters, so that the
-- two do not fight over the pixels where they overlap.
layerDepth :: Float
layerDepth = 0.002

-- Pointing --------------------------------------------------------------------

-- | Where a window is: the position of its center and its three axes in the room.
data Frame = Frame
  { frameOrigin :: Vector3,
    frameX :: Vector3,
    frameY :: Vector3,
    -- | The way the front of the window faces
    frameZ :: Vector3
  }
  deriving (Eq, Show)

-- | The frame of a node, given its position and the three rows of its basis. The
-- engine hands over the matrix by rows, so each axis is made of one component of
-- every row.
frameOfRows :: Vector3 -> Vector3 -> Vector3 -> Vector3 -> Frame
frameOfRows origin (Vector3 xx xy xz) (Vector3 yx yy yz) (Vector3 zx zy zz) =
  Frame origin (Vector3 xx yx zx) (Vector3 xy yy zy) (Vector3 xz yz zz)

-- | How many times larger than its size the window is, which the length of its axes
-- says.
scaleOfFrame :: Frame -> Float
scaleOfFrame frame = sqrt (dot (frameX frame) (frameX frame))

-- | The same frame with axes of length one, so that 'rayHit' can measure it.
unscaled :: Frame -> Frame
unscaled frame
  | scale < 1.0e-6 = frame
  | otherwise = frame {frameX = divide (frameX frame), frameY = divide (frameY frame), frameZ = divide (frameZ frame)}
  where
    scale = scaleOfFrame frame
    divide (Vector3 a b c) = Vector3 (a / scale) (b / scale) (c / scale)

dot :: Vector3 -> Vector3 -> Float
dot (Vector3 a b c) (Vector3 d e f) = a * d + b * e + c * f

minus :: Vector3 -> Vector3 -> Vector3
minus (Vector3 a b c) (Vector3 d e f) = Vector3 (a - d) (b - e) (c - f)

-- | Where a ray hits the front of a window, given the frame of the window, its
-- size in pixels, how many pixels make a meter, and the ray (its origin and its
-- direction). It gives the distance along the ray and the position in the
-- window, in pixels from the top left corner. Nothing if the ray misses the
-- window, or comes from behind it.
rayHit :: Frame -> (Int, Int) -> Float -> Vector3 -> Vector3 -> Maybe (Float, Double, Double)
rayHit frame (width, height) perMeter rayOrigin direction
  | facing >= -1.0e-6 = Nothing
  | distance <= 0 = Nothing
  | abs localX > meterWidth / 2 || abs localY > meterHeight / 2 = Nothing
  | otherwise = Just (distance, realToFrac ((localX / meterWidth + 0.5) * fromIntegral width), realToFrac ((0.5 - localY / meterHeight) * fromIntegral height))
  where
    (meterWidth, meterHeight) = quadSize width height perMeter
    facing = dot direction (frameZ frame)
    distance = dot (frameOrigin frame `minus` rayOrigin) (frameZ frame) / facing
    Vector3 hx hy hz = rayOrigin `minus` frameOrigin frame
    Vector3 dx dy dz = direction
    hit = Vector3 (hx + dx * distance) (hy + dy * distance) (hz + dz * distance)
    localX = dot hit (frameX frame)
    localY = dot hit (frameY frame)
