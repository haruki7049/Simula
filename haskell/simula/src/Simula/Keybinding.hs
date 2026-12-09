-- | The keys of the compositor itself, and where every key of the engine goes.
--
-- The bindings come from the configuration: each is a combination of keys and the
-- name of an action. They work only while the mouse is captured, so that a player
-- who has the headset on and cannot see the keyboard can use them, and a window of
-- the desktop keeps its keys otherwise. The key which captures the mouse is the
-- exception: it is the same for everyone, and it works always, as there would be no
-- way back to the keys otherwise.
module Simula.Keybinding
  ( Modifier (..),
    Action (..),
    Binding (..),
    bindingsFrom,
    captureBinding,
    KeyState,
    initialKeyState,
    KeyRoute (..),
    routeKey,
  )
where

import Data.Char (toUpper)
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Godot.Enums.K (Key (..))
import Simula.Wayland.Keymap (mappedKeys)

-- | A key which changes what the other keys mean.
data Modifier = Meta | Shift | Alt | Ctrl
  deriving (Eq, Ord, Show)

-- | What a key of the compositor does.
data Action
  = LaunchTerminal
  | TerminateWindow
  | ToggleCapture
  deriving (Eq, Show)

-- | A combination: the key, with exactly these modifiers held.
data Binding = Binding
  { bindingModifiers :: Set Modifier,
    bindingKey :: Key,
    bindingAction :: Action
  }
  deriving (Eq, Show)

-- | The key which captures the mouse, or gives it back: Super, Alt and F12.
captureBinding :: Binding
captureBinding = Binding (Set.fromList [Meta, Alt]) KeyF12 ToggleCapture

-- | The action of a name of the configuration, if Simula has it. The configuration
-- is that of the original, which has many more actions than there are here.
actionNamed :: String -> Maybe Action
actionNamed name = case name of
  "launchTerminal" -> Just LaunchTerminal
  "terminateWindow" -> Just TerminateWindow
  _ -> Nothing

modifierNamed :: String -> Maybe Modifier
modifierNamed name = case name of
  "KEY_MASK_META" -> Just Meta
  "KEY_MASK_SHIFT" -> Just Shift
  "KEY_MASK_ALT" -> Just Alt
  "KEY_MASK_CTRL" -> Just Ctrl
  _ -> Nothing

-- | The name Godot gives to a key: @KeyBackspace@ is @KEY_BACKSPACE@.
keyName :: Key -> String
keyName key = "KEY_" ++ map toUpper (drop 3 (show key))

keysByName :: Map String Key
keysByName = Map.fromList [(keyName key, key) | key <- mappedKeys]

-- | Makes the bindings of the configuration, given a combination of keys and the
-- name of an action for each. A binding whose action Simula does not have is left
-- out without a word; one whose keys cannot be understood is left out, and the
-- notes say why.
bindingsFrom :: [([String], String)] -> ([Binding], [String])
bindingsFrom shortcuts = (concat found, concat notes)
  where
    (found, notes) = unzip (map one shortcuts)
    one (combination, actionName) = case actionNamed actionName of
      Nothing -> ([], [])
      Just action -> case parseCombination combination of
        Right (modifiers, key) -> ([Binding modifiers key action], [])
        Left reason -> ([], ["The key binding for " ++ actionName ++ " is left out: " ++ reason])

parseCombination :: [String] -> Either String (Set Modifier, Key)
parseCombination names = case (unknown, keys) of
  (name : _, _) -> Left ("there is no key named " ++ name)
  ([], [key]) -> Right (Set.fromList modifiers, key)
  ([], []) -> Left "there is no key in the combination"
  ([], _) -> Left "there is more than one key in the combination"
  where
    (modifierNames, rest) = partition (\name -> modifierNamed name /= Nothing) names
    modifiers = mapMaybe modifierNamed modifierNames
    keys = mapMaybe (`Map.lookup` keysByName) rest
    unknown = [name | name <- rest, Map.notMember name keysByName]

-- What is held and what is taken ------------------------------------------------

-- | The modifiers which are held, and the keys of the compositor which have been
-- pressed and are not released yet.
data KeyState = KeyState
  { held :: Set Modifier,
    taken :: Set Key
  }
  deriving (Eq, Show)

initialKeyState :: KeyState
initialKeyState = KeyState Set.empty Set.empty

-- | What becomes of a key of the engine.
data KeyRoute
  = -- | The compositor does what the key says
    RunAction Action
  | -- | A key of the compositor, but not a press: no one is to hear of it
    Swallow
  | -- | The focused client hears of it
    ToClient
  | -- | A repeat of a key of a client: the client repeats keys by itself
    Ignore
  deriving (Eq, Show)

modifierOf :: Key -> Maybe Modifier
modifierOf key = case key of
  KeyMeta -> Just Meta
  KeyShift -> Just Shift
  KeyAlt -> Just Alt
  KeyCtrl -> Just Ctrl
  _ -> Nothing

-- | Where a key goes, given the bindings, whether the mouse is captured, the key,
-- whether it was pressed and whether it is a repeat. The modifiers go to the
-- client like any key; they are only noted.
routeKey :: [Binding] -> Bool -> Key -> Bool -> Bool -> KeyState -> (KeyRoute, KeyState)
routeKey bindings isCaptured key pressed echo state = case modifierOf key of
  Just modifier ->
    let held' = if pressed then Set.insert modifier (held state) else Set.delete modifier (held state)
     in (if echo then Ignore else ToClient, state {held = held'})
  Nothing
    | Set.member key (taken state) && not (pressed && not echo) ->
        (Swallow, if pressed then state else state {taken = Set.delete key (taken state)})
    | pressed && not echo, Just binding <- matching ->
        (RunAction (bindingAction binding), state {taken = Set.insert key (taken state)})
    | echo -> (Ignore, state)
    | otherwise -> (ToClient, state)
  where
    usable = captureBinding : if isCaptured then bindings else []
    matching = case [b | b <- usable, bindingKey b == key, bindingModifiers b == held state] of
      b : _ -> Just b
      [] -> Nothing
