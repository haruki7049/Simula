-- | The clipboard between the Wayland clients of Simula.
module Simula.E2E.ClipboardSpec (spec) where

import Simula.E2E.Clipboard (copy, roundTrip)
import Simula.E2E.Game (needs, runningIn, withSimula)
import Test.Hspec (Spec, describe, it)

-- | The tests, given what the tests of the game lack, if they lack something.
spec :: Maybe String -> Spec
spec missing =
  describe "the clipboard between the clients of Simula" $
    runningIn (withSimula <$ needs missing) $ do
      it "keeps the characters which are not ASCII" $ \simula ->
        roundTrip simula "日本語のテキスト, café, 🙂"
      it "pastes the latest copy when there are several" $ \simula -> do
        copy simula "the first"
        roundTrip simula "the second"
      it "pastes text which is larger than a pipe holds" $ \simula ->
        roundTrip simula (concat (replicate 20000 "0123456789abcdef\n"))
