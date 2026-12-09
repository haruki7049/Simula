module Simula.KeybindingSpec (spec) where

import Data.Set qualified as Set
import Godot.Enums.K (Key (..))
import Simula.Config (Configuration (..), KeyboardShortcut (..), defaultConfiguration)
import Simula.Keybinding
import Test.Hspec

-- | A binding of the original: Super and the slash start a terminal.
terminal :: Binding
terminal = Binding (Set.fromList [Meta]) KeySlash LaunchTerminal

close :: Binding
close = Binding (Set.fromList [Meta]) KeyBackspace TerminateWindow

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
    it "reads a combination of the configuration" $
      bindingsFrom [(["KEY_MASK_META", "KEY_SLASH"], "launchTerminal")] `shouldBe` ([terminal], [])
    it "does not mind the order of the names" $
      bindingsFrom [(["KEY_SLASH", "KEY_MASK_META"], "launchTerminal")] `shouldBe` ([terminal], [])
    it "reads the modifiers which a binding has" $
      fst (bindingsFrom [(["KEY_MASK_META", "KEY_MASK_SHIFT", "KEY_BACKSPACE"], "terminateWindow")])
        `shouldBe` [Binding (Set.fromList [Meta, Shift]) KeyBackspace TerminateWindow]
    it "leaves out the actions which Simula does not have, without a word" $
      bindingsFrom [(["KEY_MASK_META", "KEY_A"], "launchAppLauncher"), (["KEY_MASK_META", "KEY_R"], "emacsclient -c")]
        `shouldBe` ([], [])
    it "leaves out a key which does not exist, and says so" $ do
      let (found, notes) = bindingsFrom [(["KEY_MASK_META", "KEY_NOPE"], "launchTerminal")]
      found `shouldBe` []
      notes `shouldSatisfy` (\ns -> case ns of [note] -> "KEY_NOPE" `elem` words note; _ -> False)
    it "makes the two bindings of the defaults, which are those of the original, and has nothing to say" $
      bindingsFrom [(_keyCombination k, _keyAction k) | k <- _keyBindings defaultConfiguration]
        `shouldBe` ([close, terminal], [])
    it "leaves out a combination without a key, or with two" $ do
      fst (bindingsFrom [(["KEY_MASK_META"], "launchTerminal")]) `shouldBe` []
      fst (bindingsFrom [(["KEY_A", "KEY_B"], "launchTerminal")]) `shouldBe` []

  describe "routeKey" $ do
    it "runs a binding while the mouse is captured" $
      play True [(KeyMeta, True, False), (KeySlash, True, False)] `shouldBe` [ToClient, RunAction LaunchTerminal]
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
        `shouldBe` [ToClient, RunAction LaunchTerminal, Swallow, Swallow]
    it "does not swallow the key when it is pressed again" $
      play True [(KeyMeta, True, False), (KeySlash, True, False), (KeySlash, False, False), (KeySlash, True, False)]
        `shouldBe` [ToClient, RunAction LaunchTerminal, Swallow, RunAction LaunchTerminal]
    it "swallows the release even if the modifier went first" $
      play True [(KeyMeta, True, False), (KeySlash, True, False), (KeyMeta, False, False), (KeySlash, False, False)]
        `shouldBe` [ToClient, RunAction LaunchTerminal, ToClient, Swallow]
    it "gives the other keys to the client, pressed or released" $
      play True [(KeyN, True, False), (KeyN, False, False)] `shouldBe` [ToClient, ToClient]
    it "does not repeat the keys of a client, as the client repeats them" $
      play True [(KeyN, True, True)] `shouldBe` [Ignore]

  describe "the key which captures the mouse" $ do
    let events = [(KeyMeta, True, False), (KeyAlt, True, False), (KeyF12, True, False), (KeyF12, False, False)]
    it "works while the mouse is captured" $
      play True events `shouldBe` [ToClient, ToClient, RunAction ToggleCapture, Swallow]
    it "works while the mouse is not captured" $
      play False events `shouldBe` [ToClient, ToClient, RunAction ToggleCapture, Swallow]
    it "is not the key which F1, F2 and F3 were" $
      play True [(KeyF1, True, False), (KeyF2, True, False), (KeyF3, True, False)] `shouldBe` replicate 3 ToClient
