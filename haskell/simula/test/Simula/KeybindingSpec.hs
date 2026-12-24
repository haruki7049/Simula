module Simula.KeybindingSpec (spec) where

import Data.Containers.ListUtils (nubOrd)
import Data.Set qualified as Set
import Godot.Enums.K (Key (..))
import Simula.Config (Configuration (..), KeyboardShortcut (..), defaultConfiguration)
import Simula.Keybinding
  ( Action (Click, Hold, Quit, Shell, TerminateWindow),
    Binding (Binding),
    Button (ButtonLeft, ButtonRight),
    Command (Do, ToggleCapture),
    Hold (..),
    HoldBehavior (..),
    KeyRoute (..),
    Modifier (Meta, Shift),
    bindingsFrom,
    holdStep,
    initialKeyState,
    letsGoWithKey,
    routeKey,
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | Super and the slash start a terminal.
terminal :: Binding
terminal = Binding (Set.fromList [Meta]) KeySlash (Do (Shell "foot"))

close :: Binding
close = Binding (Set.fromList [Meta]) KeyBackspace (Do TerminateWindow)

bindings :: [Binding]
bindings = [terminal, close]

-- | Feeds the events (key, pressed, repeat) in turn, and gives the routes.
play :: Bool -> [(Key, Bool, Bool)] -> [KeyRoute]
play isCaptured = go initialKeyState
  where
    go _ [] = []
    go state ((key, pressed, echo) : rest) =
      let (route, state') = routeKey bindings isCaptured key pressed echo state
       in route : go state' rest

spec :: Spec
spec = do
  describe "bindingsFrom" $ do
    it "makes a binding of the configuration" $
      bindingsFrom [([Meta], "KEY_SLASH", Shell "foot")] `shouldBe` ([terminal], [])
    it "keeps all the modifiers which a binding has" $
      fst (bindingsFrom [([Meta, Shift], "KEY_BACKSPACE", TerminateWindow)])
        `shouldBe` [Binding (Set.fromList [Meta, Shift]) KeyBackspace (Do TerminateWindow)]
    it "does not mind the order of the modifiers" $
      bindingsFrom [([Shift, Meta], "KEY_A", Shell "foot")] `shouldBe` bindingsFrom [([Meta, Shift], "KEY_A", Shell "foot")]
    it "makes a binding which runs a command of the shell" $
      fst (bindingsFrom [([Meta], "KEY_K", Shell "firefox -new-window")])
        `shouldBe` [Binding (Set.fromList [Meta]) KeyK (Do (Shell "firefox -new-window"))]
    it "leaves out a key which does not exist, and says so" $ do
      let (found, notes) = bindingsFrom [([Meta], "KEY_NOPE", Shell "foot")]
      found `shouldBe` []
      notes `shouldSatisfy` (\case [note] -> "KEY_NOPE" `elem` words note; _ -> False)
    it "makes all the bindings of the defaults, and has nothing to say" $ do
      let (found, notes) = bindingsFrom [(_keyModifiers k, _key k, _keyAction k) | k <- _keyBindings defaultConfiguration]
      notes `shouldBe` []
      length found `shouldBe` length (_keyBindings defaultConfiguration)
      take 2 found `shouldBe` [close, terminal]
    it "makes a binding of an action of the pointer" $
      fst (bindingsFrom [([Meta], "KEY_ENTER", Click ButtonLeft), ([Meta, Shift], "KEY_ENTER", Click ButtonRight)])
        `shouldBe` [ Binding (Set.fromList [Meta]) KeyEnter (Do (Click ButtonLeft)),
                     Binding (Set.fromList [Meta, Shift]) KeyEnter (Do (Click ButtonRight))
                   ]
    it "binds Super, Shift and Escape to quit by default" $
      [Do (_keyAction k) | k <- _keyBindings defaultConfiguration, _keyModifiers k == [Meta, Shift], _key k == "KEY_ESCAPE"]
        `shouldBe` [Do Quit]
    it "gives no two bindings of the defaults the same keys" $ do
      let keys = [(Set.fromList (_keyModifiers k), _key k) | k <- _keyBindings defaultConfiguration]
      length (nubOrd keys) `shouldBe` length keys

  describe "routeKey" $ do
    it "runs a binding while the mouse is captured" $
      play True [(KeyMeta, True, False), (KeySlash, True, False)] `shouldBe` [ToClient, RunCommand (Do (Shell "foot"))]
    it "gives the keys to the client while the mouse is not captured" $
      play False [(KeyMeta, True, False), (KeySlash, True, False)] `shouldBe` [ToClient, ToClient]
    it "needs exactly the modifiers of the binding" $
      play True [(KeyMeta, True, False), (KeyShift, True, False), (KeySlash, True, False)]
        `shouldBe` [ToClient, ToClient, ToClient]
    it "does not run a binding without its modifiers" $
      play True [(KeySlash, True, False)] `shouldBe` [ToClient]
    it "forgets a modifier which is released" $
      play True [(KeyMeta, True, False), (KeyMeta, False, False), (KeySlash, True, False)]
        `shouldBe` [ToClient, ToClient, ToClient]
    it "swallows the repeat and the release of a key which ran" $
      play True [(KeyMeta, True, False), (KeySlash, True, False), (KeySlash, True, True), (KeySlash, False, False)]
        `shouldBe` [ToClient, RunCommand (Do (Shell "foot")), Swallow, Released (Do (Shell "foot"))]
    it "does not swallow the key when it is pressed again" $
      play True [(KeyMeta, True, False), (KeySlash, True, False), (KeySlash, False, False), (KeySlash, True, False)]
        `shouldBe` [ToClient, RunCommand (Do (Shell "foot")), Released (Do (Shell "foot")), RunCommand (Do (Shell "foot"))]
    it "swallows the release even if the modifier went first" $
      play True [(KeyMeta, True, False), (KeySlash, True, False), (KeyMeta, False, False), (KeySlash, False, False)]
        `shouldBe` [ToClient, RunCommand (Do (Shell "foot")), ToClient, Released (Do (Shell "foot"))]
    it "gives the other keys to the client, pressed or released" $
      play True [(KeyN, True, False), (KeyN, False, False)] `shouldBe` [ToClient, ToClient]
    it "does not repeat the keys of a client, as the client repeats them" $
      play True [(KeyN, True, True)] `shouldBe` [Ignore]

  describe "a key which holds a button" $ do
    let holder = Binding (Set.fromList [Meta]) KeySpace (Do (Hold ButtonLeft))
        playHolding = go initialKeyState
          where
            go _ [] = []
            go state ((key, pressed, echo) : rest) =
              let (route, state') = routeKey [holder] True key pressed echo state
               in route : go state' rest
    it "runs when it is pressed, and says so when it is released, as the button lets go then" $
      playHolding [(KeyMeta, True, False), (KeySpace, True, False), (KeySpace, False, False)]
        `shouldBe` [ToClient, RunCommand (Do (Hold ButtonLeft)), Released (Do (Hold ButtonLeft))]
    it "says nothing while it repeats" $
      playHolding [(KeyMeta, True, False), (KeySpace, True, False), (KeySpace, True, True), (KeySpace, True, True)]
        `shouldBe` [ToClient, RunCommand (Do (Hold ButtonLeft)), Swallow, Swallow]
    it "says so when it is released after the modifier" $
      playHolding [(KeyMeta, True, False), (KeySpace, True, False), (KeyMeta, False, False), (KeySpace, False, False)]
        `shouldBe` [ToClient, RunCommand (Do (Hold ButtonLeft)), ToClient, Released (Do (Hold ButtonLeft))]

  describe "the key which captures the mouse" $ do
    let events = [(KeyMeta, True, False), (KeyAlt, True, False), (KeyF12, True, False), (KeyF12, False, False)]
    it "works while the mouse is captured" $
      play True events `shouldBe` [ToClient, ToClient, RunCommand ToggleCapture, Released ToggleCapture]
    it "works while the mouse is not captured" $
      play False events `shouldBe` [ToClient, ToClient, RunCommand ToggleCapture, Released ToggleCapture]
    it "is not the key which F1, F2 and F3 were" $
      play True [(KeyF1, True, False), (KeyF2, True, False), (KeyF3, True, False)] `shouldBe` replicate 3 ToClient

  -- The trigger key of fcitx5 (Control+Shift+space in ~/.config/fcitx5/config) is not to be taken by the
  -- compositor while the mouse is captured, with the bindings of the defaults.
  describe "the trigger key of an input method (the bindings of the defaults)" $ do
    let (defaults, _) = bindingsFrom [(_keyModifiers k, _key k, _keyAction k) | k <- _keyBindings defaultConfiguration]
        playDefaults = go initialKeyState
          where
            go _ [] = []
            go state ((key, pressed, echo) : rest) =
              let (route, state') = routeKey defaults True key pressed echo state
               in route : go state' rest
        keys = [KeyCtrl, KeyShift, KeySpace]
    it "gives Ctrl, Shift and Space to the client, pressed and released" $
      playDefaults ([(key, True, False) | key <- keys] ++ [(key, False, False) | key <- reverse keys])
        `shouldBe` replicate 6 ToClient

  describe "holdStep" $ do
    it "takes hold when nothing is held, however the keys behave" $ do
      holdStep WhileHeld False `shouldBe` Take
      holdStep Toggle False `shouldBe` Take
    it "lets go with the second press when one press holds and the next lets go" $
      holdStep Toggle True `shouldBe` Let
    it "leaves it as it is when a press comes while the key is held, as the key repeats" $
      holdStep WhileHeld True `shouldBe` Keep

  describe "letsGoWithKey" $
    it "lets go with the key only when the key holds while it is down" $ do
      letsGoWithKey WhileHeld `shouldBe` True
      letsGoWithKey Toggle `shouldBe` False
