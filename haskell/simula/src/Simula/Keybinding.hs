-- | The keys of the compositor itself, and where every key of the engine goes.
--
-- The bindings come from the configuration: each is a combination of keys and the
-- name of an action. They work only while the mouse is captured, so that a player
-- who has the headset on and cannot see the keyboard can use them, and a window of
-- the desktop keeps its keys otherwise. The pointer is the head, so the clicks, the
-- scrolling and the moving and scaling of the windows are actions too. The key which captures the mouse is the
-- exception: it is the same for everyone, and it works always, as there would be no
-- way back to the keys otherwise.
module Simula.Keybinding
  ( Modifier (..),
    Button (..),
    Direction (..),
    Scale (..),
    HoldBehavior (..),
    Hold (..),
    holdStep,
    letsGoWithKey,
    Action (..),
    Command (..),
    Binding (..),
    bindingsFrom,
    captureBinding,
    KeyState,
    initialKeyState,
    heldModifiers,
    KeyRoute (..),
    routeKey,
  )
where

import Data.Char (toUpper)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Dhall (FromDhall (..), ToDhall (..), genericAutoWith, genericToDhallWith)
import Dhall qualified
import GHC.Generics (Generic)
import Godot.Enums.K (Key (..))
import Simula.Wayland.Keymap (mappedKeys)

-- | A key which changes what the other keys mean. In the configuration it is a
-- Dhall union of the same name, so that a name which does not exist is an error of
-- types.
data Modifier = Meta | Shift | Alt | Ctrl
  deriving (Eq, Ord, Show, Generic)

instance FromDhall Modifier

instance ToDhall Modifier

-- | A button of the pointer. In the configuration it is a Dhall union (@Button.Left@),
-- whose names are those of the constructors without @Button@.
data Button = ButtonLeft | ButtonMiddle | ButtonRight
  deriving (Eq, Ord, Show, Generic)

-- | A direction of the wheel. In the configuration it is a Dhall union
-- (@Direction.Up@), like 'Button'.
data Direction = DirectionUp | DirectionDown | DirectionLeft | DirectionRight
  deriving (Eq, Show, Generic)

-- | Whether a window becomes larger or smaller. In the configuration it is a Dhall
-- union (@Scale.Larger@).
data Scale = Larger | Smaller
  deriving (Eq, Show, Generic)

-- | What a key which holds a button of the pointer, or holds a window to move it,
-- does. In the configuration it is a Dhall union (@HoldBehavior.WhileHeld@).
data HoldBehavior
  = -- | The button is down while the key is down
    WhileHeld
  | -- | One press of the key puts the button down, and the next one lets it go
    Toggle
  deriving (Eq, Show, Generic)

-- | What the key of a hold does, given what it holds: whether the button is down, or the window
-- is held.
data Hold
  = -- | Takes hold
    Take
  | -- | Lets go
    Let
  | -- | Leaves it as it is
    Keep
  deriving (Eq, Show)

-- | What the press of a key which holds does, given whether it holds already. With one press which
-- holds and one which lets go, the second one lets go; while the key is held, a second press
-- (the key repeating) changes nothing.
holdStep :: HoldBehavior -> Bool -> Hold
holdStep _ False = Take
holdStep Toggle True = Let
holdStep WhileHeld True = Keep

-- | Whether what a key holds is let go of when the key is.
letsGoWithKey :: HoldBehavior -> Bool
letsGoWithKey = (== WhileHeld)

-- | The names of the alternatives of a union of the configuration are those of the
-- constructors without the prefix, which keeps them from being those of 'Either'.
withoutPrefix :: Int -> Dhall.InterpretOptions
withoutPrefix count = Dhall.defaultInterpretOptions {Dhall.constructorModifier = Text.drop count}

instance FromDhall Button where
  autoWith _ = genericAutoWith (withoutPrefix 6)

instance ToDhall Button where
  injectWith _ = genericToDhallWith (withoutPrefix 6)

instance FromDhall Direction where
  autoWith _ = genericAutoWith (withoutPrefix 9)

instance ToDhall Direction where
  injectWith _ = genericToDhallWith (withoutPrefix 9)

instance FromDhall Scale

instance ToDhall Scale

instance FromDhall HoldBehavior

instance ToDhall HoldBehavior

-- | What a binding of the configuration can do. Every action here is done; one
-- which is not done yet is not here, so that the configuration cannot name it.
data Action
  = TerminateWindow
  | -- | Runs a command of the shell
    Shell String
  | -- | Presses the button of the pointer and lets it go
    Click Button
  | -- | Holds the button of the pointer down (see 'HoldBehavior')
    Hold Button
  | -- | Turns the wheel of the pointer by a step
    Scroll Direction
  | -- | Holds the window under the pointer, which goes where the head points (see
    -- 'HoldBehavior')
    MoveWindow
  | -- | Makes the window under the pointer larger or smaller by a tenth
    ScaleWindow Scale
  | -- | Quits Simula, with the exit code 0, at once
    Quit
  deriving (Eq, Show, Generic)

instance FromDhall Action

instance ToDhall Action

-- | What a key of the compositor does: an action of the configuration, or the
-- capture of the mouse, which is not in the configuration.
data Command
  = Do Action
  | ToggleCapture
  deriving (Eq, Show)

-- | A combination: the key, with exactly these modifiers held.
data Binding = Binding
  { bindingModifiers :: Set Modifier,
    bindingKey :: Key,
    bindingCommand :: Command
  }
  deriving (Eq, Show)

-- | The key which captures the mouse, or gives it back: Super, Alt and F12.
captureBinding :: Binding
captureBinding = Binding (Set.fromList [Meta, Alt]) KeyF12 ToggleCapture

-- | The name Godot gives to a key: @KeyBackspace@ is @KEY_BACKSPACE@.
keyName :: Key -> String
keyName key = "KEY_" ++ map toUpper (drop 3 (show key))

keysByName :: Map String Key
keysByName = Map.fromList [(keyName key, key) | key <- mappedKeys]

-- | Makes the bindings of the configuration, given the modifiers, the name of the
-- key and the action of each. A binding whose key does not exist is left out, and
-- the notes say so: the names of the keys are text, as there are too many to be a
-- union.
bindingsFrom :: [([Modifier], String, Action)] -> ([Binding], [String])
bindingsFrom shortcuts = (concat found, concat notes)
  where
    (found, notes) = unzip (map one shortcuts)
    one (modifiers, name, action) = case Map.lookup name keysByName of
      Just key -> ([Binding (Set.fromList modifiers) key (Do action)], [])
      Nothing -> ([], ["The key binding for " ++ show action ++ " is left out: there is no key named " ++ name])

-- What is held and what is taken ------------------------------------------------

-- | The modifiers which are held, and the keys of the compositor which have been
-- pressed and are not released yet.
data KeyState = KeyState
  { held :: Set Modifier,
    taken :: Map Key Command
  }
  deriving (Eq, Show)

initialKeyState :: KeyState
initialKeyState = KeyState Set.empty Map.empty

-- | What becomes of a key of the engine.
data KeyRoute
  = -- | The compositor does what the key says
    RunCommand Command
  | -- | A key of the compositor, but not a press: no one is to hear of it
    Swallow
  | -- | A key of the compositor which ran is released: the command is told, as a
    -- button which is held lets go with it
    Released Command
  | -- | The focused client hears of it
    ToClient
  | -- | A repeat of a key of a client: the client repeats keys by itself
    Ignore
  deriving (Eq, Show)

-- | The modifiers which are held.
heldModifiers :: KeyState -> Set Modifier
heldModifiers = held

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
    | Just command <- Map.lookup key (taken state),
      not (pressed && not echo) ->
        if pressed
          then (Swallow, state)
          else (Released command, state {taken = Map.delete key (taken state)})
    | pressed && not echo,
      Just binding <- matching ->
        (RunCommand (bindingCommand binding), state {taken = Map.insert key (bindingCommand binding) (taken state)})
    | echo -> (Ignore, state)
    | otherwise -> (ToClient, state)
  where
    usable = captureBinding : if isCaptured then bindings else []
    matching = case [b | b <- usable, bindingKey b == key, bindingModifiers b == held state] of
      b : _ -> Just b
      [] -> Nothing
