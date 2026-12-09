module Simula.KeybindingSpec (spec) where

import Data.Set qualified as Set
import Godot.Enums.K (Key (..))
import Simula.Config (Configuration (..), KeyboardShortcut (..), defaultConfiguration)
import Simula.Keybinding
import Test.Hspec

-- | Super and the slash start a terminal.
terminal :: Binding
terminal = Binding (Set.fromList [Meta]) KeySlash (Do LaunchTerminal)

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
      bindingsFrom [([Meta], "KEY_SLASH", LaunchTerminal)] `shouldBe` ([terminal], [])
    it "keeps all the modifiers which a binding has" $
      fst (bindingsFrom [([Meta, Shift], "KEY_BACKSPACE", TerminateWindow)])
        `shouldBe` [Binding (Set.fromList [Meta, Shift]) KeyBackspace (Do TerminateWindow)]
    it "does not mind the order of the modifiers" $
      bindingsFrom [([Shift, Meta], "KEY_A", LaunchTerminal)] `shouldBe` bindingsFrom [([Meta, Shift], "KEY_A", LaunchTerminal)]
    it "makes a binding which runs a command of the shell" $
      fst (bindingsFrom [([Meta], "KEY_K", Shell "firefox -new-window")])
        `shouldBe` [Binding (Set.fromList [Meta]) KeyK (Do (Shell "firefox -new-window"))]
    it "leaves out a key which does not exist, and says so" $ do
      let (found, notes) = bindingsFrom [([Meta], "KEY_NOPE", LaunchTerminal)]
      found `shouldBe` []
      notes `shouldSatisfy` (\ns -> case ns of [note] -> "KEY_NOPE" `elem` words note; _ -> False)
    it "makes the two bindings of the defaults, and has nothing to say" $
      bindingsFrom [(_keyModifiers k, _key k, _keyAction k) | k <- _keyBindings defaultConfiguration]
        `shouldBe` ([close, terminal], [])

  describe "routeKey" $ do
    it "runs a binding while the mouse is captured" $
      play True [(KeyMeta, True, False), (KeySlash, True, False)] `shouldBe` [ToClient, RunCommand (Do LaunchTerminal)]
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
        `shouldBe` [ToClient, RunCommand (Do LaunchTerminal), Swallow, Swallow]
    it "does not swallow the key when it is pressed again" $
      play True [(KeyMeta, True, False), (KeySlash, True, False), (KeySlash, False, False), (KeySlash, True, False)]
        `shouldBe` [ToClient, RunCommand (Do LaunchTerminal), Swallow, RunCommand (Do LaunchTerminal)]
    it "swallows the release even if the modifier went first" $
      play True [(KeyMeta, True, False), (KeySlash, True, False), (KeyMeta, False, False), (KeySlash, False, False)]
        `shouldBe` [ToClient, RunCommand (Do LaunchTerminal), ToClient, Swallow]
    it "gives the other keys to the client, pressed or released" $
      play True [(KeyN, True, False), (KeyN, False, False)] `shouldBe` [ToClient, ToClient]
    it "does not repeat the keys of a client, as the client repeats them" $
      play True [(KeyN, True, True)] `shouldBe` [Ignore]

  describe "the key which captures the mouse" $ do
    let events = [(KeyMeta, True, False), (KeyAlt, True, False), (KeyF12, True, False), (KeyF12, False, False)]
    it "works while the mouse is captured" $
      play True events `shouldBe` [ToClient, ToClient, RunCommand ToggleCapture, Swallow]
    it "works while the mouse is not captured" $
      play False events `shouldBe` [ToClient, ToClient, RunCommand ToggleCapture, Swallow]
    it "is not the key which F1, F2 and F3 were" $
      play True [(KeyF1, True, False), (KeyF2, True, False), (KeyF3, True, False)] `shouldBe` replicate 3 ToClient
