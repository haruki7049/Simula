-- | What @SIMULA_DEBUG@ turns on. It is for debugging, and the only variable of the
-- environment which Simula reads for that: a list of entries, separated by commas, like
-- @SIMULA_DEBUG=keys,head-yaw@. An entry is a name, or @name=value@. A value cannot hold
-- a comma, so a list in a value is separated by plus signs (@bench-scales=1+2+4@).
--
-- * @keys@: the log tells of every key which the engine hands over.
-- * @perf@: the log tells once a second what the compositor costs (see
--   "Simula.Wayland.Perf").
-- * @head-yaw@, @head-pitch@ and @head-walk@: the camera of the desktop window moves
--   by itself (see "Simula.DebugHead"). Only one of them is used, the first.
-- * @dmabuf=copy@: every DMA-BUF is copied through the CPU, not imported.
-- * @upload=direct@: the images of a window are drawn as they are, without the copy by the
--   GPU into a texture of its own.
-- * @memory=device@: the images of a window are put in the memory of the GPU which the CPU can
--   write, if there is some.
-- * @button=1.5+4@: the left button of the pointer is pressed 1.5 seconds after the pointer first
--   enters a window, and let go of 4 seconds after that, as if its key were held, so that a drag can
--   be tried without a keyboard (the pointer is the head, as always).
-- * @inject-keys=PATH@: the keys of the file are handed to the compositor as if a keyboard gave them
--   (see "Simula.Wayland.Inject"), so that a test can type without a device. Needs no seat.
-- * @smoke@: builds the scene without a headset, checks it and quits.
-- * @bench@: runs the benchmark scenario by itself (see "Simula.Bench"). The driver of
--   @just bench@ is told what to do by @bench-scales@ (like @1+2+4@), @bench-xr=off@,
--   @bench-vsync=off@ and @bench-project@ (the Godot project); the game takes those names and
--   does nothing with them.
module Simula.Debug
  ( Debug (..),
    noDebug,
    parseDebug,
    entries,
    entryValue,
  )
where

import Data.List (stripPrefix)
import Simula.DebugHead (Motion, parseMotion)

-- | What is turned on.
data Debug = Debug
  { -- | Whether the log tells of every key
    debugKeys :: Bool,
    -- | Whether the log tells what the compositor costs
    debugPerf :: Bool,
    -- | How the head moves by itself
    debugHead :: Maybe Motion,
    -- | Whether every DMA-BUF is copied through the CPU
    debugCopyDmabuf :: Bool,
    -- | Whether the images of a window are drawn as they are
    debugDirectUpload :: Bool,
    -- | Whether the images of a window are put in the memory of the GPU which the CPU can write
    debugDeviceMemory :: Bool,
    -- | When the left button is pressed and let go of, in milliseconds after the pointer first enters a window
    debugButton :: Maybe (Int, Int),
    -- | Whether the game is the smoke test
    debugSmoke :: Bool,
    -- | Whether the game runs the benchmark scenario
    debugBench :: Bool,
    -- | The file whose lines are keys which the game hears of as if a keyboard gave them
    debugInjectKeys :: Maybe FilePath,
    -- | The path which the pictures of the game are saved by (screenshot in SIMULA_DEBUG)
    debugScreenshot :: Maybe FilePath
  }
  deriving (Eq, Show)

-- | Nothing turned on.
noDebug :: Debug
noDebug = Debug False False Nothing False False False Nothing False False Nothing Nothing

-- | The entries of the value, as names and their values: @a,b=c@ is @a@ and @b@ with @c@. The
-- value is what follows the first @=@.
entries :: Maybe String -> [(String, Maybe String)]
entries Nothing = []
entries (Just value) = [split entry | entry <- splitOn ',' value, not (null entry)]
  where
    split entry = case break (== '=') entry of
      (name, []) -> (name, Nothing)
      (name, _ : rest) -> (name, Just rest)

-- | The value of the first entry with the name. Nothing if there is none, or it has no value.
entryValue :: String -> Maybe String -> Maybe String
entryValue name value = case [found | (entryName, found) <- entries value, entryName == name] of
  Just found : _ -> Just found
  _ -> Nothing

-- | Reads the value of @SIMULA_DEBUG@ (nothing turned on if it is not set). The
-- notes are what is to be told to the user: a name which is not known, a value which is not
-- known, and a second motion of the head.
parseDebug :: Maybe String -> (Debug, [String])
parseDebug = foldl step (noDebug, []) . entries
  where
    step (current, notes) (name, given)
      | name == "keys", Nothing <- given = (current {debugKeys = True}, notes)
      | name == "perf", Nothing <- given = (current {debugPerf = True}, notes)
      | name == "smoke", Nothing <- given = (current {debugSmoke = True}, notes)
      | name == "bench", Nothing <- given = (current {debugBench = True}, notes)
      | name == "button",
        Just value <- given = case parseButton value of
          Just times -> (current {debugButton = Just times}, notes)
          Nothing -> (current, notes ++ ["SIMULA_DEBUG has " ++ show (render name given) ++ ", which is not known; button takes two numbers of seconds, like button=1.5+4, with the second after the first"])
      | name == "inject-keys",
        Just path <- given,
        not (null path) =
          (current {debugInjectKeys = Just path}, notes)
      | name == "screenshot",
        Just path <- given,
        not (null path) =
          (current {debugScreenshot = Just path}, notes)
      | name == "dmabuf" = valued "copy" (\x -> x {debugCopyDmabuf = True})
      | name == "upload" = valued "direct" (\x -> x {debugDirectUpload = True})
      | name == "memory" = valued "device" (\x -> x {debugDeviceMemory = True})
      | name `elem` ["bench-scales", "bench-project", "bench-xr", "bench-vsync"],
        Just _ <- given =
          (current, notes)
      | Just motionName <- stripPrefix "head-" name,
        Just motion <- parseMotion motionName,
        Nothing <- given = case debugHead current of
          Nothing -> (current {debugHead = Just motion}, notes)
          Just _ -> (current, notes ++ ["SIMULA_DEBUG names more than one motion of the head; the first is used, and " ++ name ++ " is not"])
      | otherwise = (current, notes ++ ["SIMULA_DEBUG has " ++ show (render name given) ++ ", which is not known; the entries are " ++ known])
      where
        valued wanted change
          | given == Just wanted = (change current, notes)
          | otherwise = (current, notes ++ ["SIMULA_DEBUG has " ++ show (render name given) ++ ", which is not known; " ++ name ++ " takes " ++ wanted])

    render name = maybe name (\v -> name ++ "=" ++ v)
    known = "keys, perf, head-yaw, head-pitch, head-walk, button=, inject-keys=, screenshot=, dmabuf=copy, upload=direct, memory=device, smoke, bench, bench-scales=, bench-xr=, bench-vsync= and bench-project="

-- | The seconds at which the button is pressed and let go of, as milliseconds: @1.5+4@ is
-- @(1500, 4000)@. The second is after the first.
parseButton :: String -> Maybe (Int, Int)
parseButton value = case splitOn '+' value of
  [from, to] -> do
    pressed <- seconds from
    released <- seconds to
    if released > pressed then Just (pressed, released) else Nothing
  _ -> Nothing
  where
    seconds text = case reads text :: [(Double, String)] of
      [(found, "")] | found >= 0 -> Just (round (found * 1000))
      _ -> Nothing

splitOn :: Char -> String -> [String]
splitOn separator text = case break (== separator) text of
  (before, []) -> [before]
  (before, _ : rest) -> before : splitOn separator rest
