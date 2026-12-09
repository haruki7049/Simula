-- | The decisions of the compositor about its input, independent of the engine
-- and of wlroots.
module Simula.Wayland.Stack
  ( PointerStep (..),
    pointerStep,
    Scroll (..),
    wheel,
    cooldownAfter,
    nearest,
    markerReach,
    moveCursor,
    nextFocus,
    focusAfter,
    layerSize,
    rootOf,
    layerOf,
    uvScale,
    Hotkey (..),
    hotkeyOf,
    KeyRoute (..),
    keyRoute,
    ButtonEvent (..),
    buttonEvent,
    CopyReport (..),
    reportEvery,
    noteCopy,
    describeCopyReport,
    fourcc,
    describeDmabuf,
  )
where

import Data.Bits (shiftR, (.&.))
import Data.Char (chr)
import Data.Maybe (isNothing)
import Data.Word (Word32)
import Godot.Enums.K (Key (..))
import Godot.Enums.M (MouseButton (..))
import Simula.Wayland.Keymap (evdevButton)
import Wlroots.Buffer (Dmabuf (..), Plane (..))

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

-- The windows -----------------------------------------------------------------

-- | The nearest of the hits of a ray: each is a window, the distance along the ray
-- and the position in the window. Nothing if there is none. Of two equally near, the
-- first one counts.
nearest :: [(a, Float, Double, Double)] -> Maybe (a, Float, Double, Double)
nearest [] = Nothing
nearest (first : rest) = Just (foldl closer first rest)
  where
    closer best@(_, bestDistance, _, _) candidate@(_, distance, _, _)
      | distance < bestDistance = candidate
      | otherwise = best

-- | How far along the ray the ball of the mouse goes, given the distance at which
-- the ray hits a window, if it does. A little short of the window, so that the ball
-- is not hidden in it; without a window, a little way ahead.
markerReach :: Maybe Float -> Float -> Float
markerReach hit ahead = maybe ahead (subtract 0.003) hit

-- | Where the mouse is after it has moved by the amount, kept inside of the game
-- window of the given size.
moveCursor :: (Float, Float) -> (Float, Float) -> (Float, Float) -> (Float, Float)
moveCursor (width, height) (x, y) (dx, dy) = (clamp width (x + dx), clamp height (y + dy))
  where
    clamp limit value = max 0 (min limit value)

-- | The window which gets the keyboard focus when the window goes, given the windows
-- which have had it, the latest first, and each window with whether it can have it
-- now: the latest which had it and can again, or else the newest of the others, as
-- 'nextFocus' says.
focusAfter :: (Eq a) => a -> [a] -> [(a, Bool)] -> Maybe a
focusAfter gone history windows = case [window | window <- history, window /= gone, lookup window windows == Just True] of
  window : _ -> Just window
  [] -> nextFocus gone windows

-- | The size to configure a layer surface with, given the size of the output and the
-- size which the client asks for. 0 in a direction means as much as there is, which
-- a client which is anchored to both edges of that direction asks for.
layerSize :: (Int, Int) -> (Int, Int) -> (Int, Int)
layerSize (outputWidth, outputHeight) (width, height) =
  (if width == 0 then outputWidth else width, if height == 0 then outputHeight else height)

-- | The window which gets the keyboard focus when the window goes: the newest of
-- the others which are shown. Each window is given with whether it is shown.
nextFocus :: (Eq a) => a -> [(a, Bool)] -> Maybe a
nextFocus gone windows = case [window | (window, True) <- windows, window /= gone] of
  [] -> Nothing
  left -> Just (last left)

-- | The window at the root of the tree a window is in, given each window with the
-- window it sits on, if any. A window which is not in the list is its own root, and
-- so is one in a loop, which clients cannot make but which must not hang the compositor.
rootOf :: (Eq a) => [(a, Maybe a)] -> a -> a
rootOf windows = go (length windows)
  where
    go left window = case lookup window windows of
      Just (Just above) | left > 0 -> go (left - 1) above
      _ -> window

-- | How many windows a window sits on, one above the other, given each window with
-- the window it sits on, if any: 0 for a window of a client, 1 for a popup on it,
-- 2 for a popup on that. The windows on the others are drawn after them.
layerOf :: (Eq a) => [(a, Maybe a)] -> a -> Int
layerOf windows = go (length windows) 0
  where
    go left count window = case lookup window windows of
      Just (Just above) | left > 0 -> go (left - 1) (count + 1) above
      _ -> count

-- | How much of the width of a texture a window shows, given the width of the
-- window and the width of the texture, which may be wider than the window.
uvScale :: Int -> Int -> Float
uvScale width allocated = fromIntegral width / fromIntegral (max 1 allocated)

-- The keys and the buttons ---------------------------------------------------------

-- | What the keys of the compositor itself do.
data Hotkey
  = StartTerminal
  | CloseFocused
  | ToggleCapture
  deriving (Eq, Show)

hotkeyOf :: Key -> Maybe Hotkey
hotkeyOf code = case code of
  KeyF1 -> Just StartTerminal
  KeyF2 -> Just CloseFocused
  KeyF3 -> Just ToggleCapture
  _ -> Nothing

-- | What becomes of a key of the engine.
data KeyRoute
  = -- | The compositor does what the key says
    RunHotkey Hotkey
  | -- | A key of the compositor, but not a press: no one is to hear of it
    SwallowHotkey
  | -- | The focused client hears of it
    ToClient
  | -- | A repeat of a key of a client: the client repeats keys by itself
    Ignore
  deriving (Eq, Show)

-- | Where a key goes, given the key, whether it was pressed and whether it is a
-- repeat.
keyRoute :: Key -> Bool -> Bool -> KeyRoute
keyRoute code pressed echo = case hotkeyOf code of
  Just hotkey
    | pressed && not echo -> RunHotkey hotkey
    | otherwise -> SwallowHotkey
  Nothing
    | echo -> Ignore
    | otherwise -> ToClient

-- | What a button of the mouse does to the window which has the pointer.
data ButtonEvent
  = -- | A step of the wheel, which counts when it is pressed
    ScrollStep Scroll
  | -- | A button of the pointer, as the code of Linux, and whether it is pressed
    PressButton Word32 Bool
  deriving (Eq, Show)

-- | What the button does, if it does anything, given whether it is pressed. A
-- wheel turns once, with the press; its release says nothing.
buttonEvent :: MouseButton -> Bool -> Maybe ButtonEvent
buttonEvent button pressed = case wheel button of
  Just step -> if pressed then Just (ScrollStep step) else Nothing
  Nothing -> PressButton <$> evdevButton button <*> pure pressed

-- The log of the copies ----------------------------------------------------------

-- | What the log says of a copy of pixels which has been tried.
data CopyReport
  = -- | The first failure, after copies which worked
    FirstFailure
  | -- | The copies have failed for a number of times in a row
    StillFailing Int
  | -- | The copy works again, after the number of failures
    Recovered Int
  | -- | There is nothing to say
    Quiet
  deriving (Eq, Show)

-- | Every this many failures in a row, the log says that the copy still fails. A copy
-- which fails does so with every frame, so one line for each would be most of the log.
reportEvery :: Int
reportEvery = 100

-- | What the log says of a copy, given the number of failures in a row before it and
-- whether it worked, and the number of failures in a row after it.
noteCopy :: Int -> Bool -> (Int, CopyReport)
noteCopy failures worked
  | worked = (0, if failures > 0 then Recovered failures else Quiet)
  | failures == 0 = (1, FirstFailure)
  | next `mod` reportEvery == 0 = (next, StillFailing next)
  | otherwise = (next, Quiet)
  where
    next = failures + 1

-- | The line of the log for the report, given the number of the window, what was
-- copied, its size in pixels and the reason in words, if the report has any.
describeCopyReport :: Int -> String -> (Int, Int) -> String -> CopyReport -> Maybe String
describeCopyReport window what (width, height) reason report = case report of
  FirstFailure ->
    Just (prefix ++ "the pixels of a " ++ what ++ " of " ++ show width ++ "x" ++ show height ++ " pixels cannot be copied: " ++ reason)
  StillFailing times ->
    Just (prefix ++ "the pixels still cannot be copied: " ++ show times ++ " times in a row (" ++ reason ++ ")")
  Recovered times ->
    Just (prefix ++ "the pixels can be copied again, after " ++ show times ++ " failures")
  Quiet -> Nothing
  where
    prefix = "Window " ++ show window ++ ": "

-- | The four characters of the code of a format, such as @XR24@ for XRGB8888.
fourcc :: Word32 -> String
fourcc code = [character (fromIntegral ((code `shiftR` (8 * index)) .&. 0xff)) | index <- [0 .. 3]]
  where
    character value
      | value >= 32 && value < 127 = chr value
      | otherwise = '?'

-- | A DMA-BUF in words, for the log.
describeDmabuf :: Dmabuf -> String
describeDmabuf attributes =
  "DMA-BUF (format " ++ fourcc (dmabufFormat attributes) ++ ", modifier " ++ show (dmabufModifier attributes) ++ stride ++ ")"
  where
    stride = case dmabufPlanes attributes of
      [plane] -> ", stride " ++ show (planeStride plane)
      planes -> ", " ++ show (length planes) ++ " planes"
