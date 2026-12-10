-- | What @SIMULA_DEBUG@ turns on. It is for debugging, and the only variable of the
-- environment which does that: a list of names, separated by commas, like
-- @SIMULA_DEBUG=keys,head-yaw@.
--
-- * @keys@: the log tells of every key which the engine hands over.
-- * @perf@: the log tells once a second what the compositor costs (see
--   "Simula.Wayland.Perf").
-- * @head-yaw@, @head-pitch@ and @head-walk@: the camera of the desktop window moves
--   by itself (see "Simula.DebugHead"). Only one of them is used, the first.
module Simula.Debug
  ( Debug (..),
    parseDebug,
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
    debugHead :: Maybe Motion
  }
  deriving (Eq, Show)

-- | Reads the value of @SIMULA_DEBUG@ (nothing turned on if it is not set). The
-- notes are what is to be told to the user: a name which is not known, and a second
-- motion of the head.
parseDebug :: Maybe String -> (Debug, [String])
parseDebug Nothing = (Debug False False Nothing, [])
parseDebug (Just value) = foldl step (Debug False False Nothing, []) (filter (not . null) (splitOn ',' value))
  where
    step (current, notes) name
      | name == "keys" = (current {debugKeys = True}, notes)
      | name == "perf" = (current {debugPerf = True}, notes)
      | Just motionName <- stripPrefix "head-" name,
        Just motion <- parseMotion motionName = case debugHead current of
          Nothing -> (current {debugHead = Just motion}, notes)
          Just _ -> (current, notes ++ ["SIMULA_DEBUG names more than one motion of the head; the first is used, and " ++ name ++ " is not"])
      | otherwise = (current, notes ++ ["SIMULA_DEBUG has " ++ show name ++ ", which is not known; the names are keys, perf, head-yaw, head-pitch and head-walk"])

splitOn :: Char -> String -> [String]
splitOn separator text = case break (== separator) text of
  (before, []) -> [before]
  (before, _ : rest) -> before : splitOn separator rest
