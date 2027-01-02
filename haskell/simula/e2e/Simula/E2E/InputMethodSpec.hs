-- | An input method (fcitx5) which serves the text fields of the clients.
module Simula.E2E.InputMethodSpec (spec) where

import Simula.E2E.Game (needs, runningIn)
import Simula.E2E.InputMethod (missingInputMethod, typedInto, withInputMethod)
import Test.Hspec (Spec, describe, it, runIO, shouldBe, shouldSatisfy)

-- | The tests, given what the tests of the game lack, if they lack something.
spec :: Maybe String -> Spec
spec missing =
  describe "an input method" $ do
    -- fcitx5 is the input method, foot the client with a text field, and the keys are typed into
    -- cage, which the game runs under, by a virtual keyboard (Simula.E2E.VirtualKeyboard): cage has no keyboard
    lacking <- runIO (maybe missingInputMethod (pure . Just) missing)
    runningIn (withInputMethod <$ needs lacking) $ do
      it "gives the keys which it does not use back to the client" $ \simula ->
        typedInto simula ["h", "e", "l", "l", "o", "enter"] >>= (`shouldBe` "hello\n")
      -- The module of Unicode of fcitx5 turns what is typed after Control, Alt, Shift and U
      -- into a character, and commits it (commit_string) when Enter chooses it
      it "puts the text which it commits in the text field" $ \simula -> do
        typed <- typedInto simula ["ctrl+alt+shift+u", "3", "0", "4", "2", "enter", "enter"]
        typed `shouldSatisfy` \case [character, '\n'] -> character > '\x7f'; _ -> False
