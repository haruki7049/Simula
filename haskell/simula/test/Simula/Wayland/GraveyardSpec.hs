module Simula.Wayland.GraveyardSpec (spec) where

import Simula.Wayland.Graveyard (bury, contents, empty, tick)
import Test.Hspec (Spec, it, shouldBe)

spec :: Spec
spec = do
  it "frees a thing after its frames" $ do
    let (one, first) = tick (bury 2 'a' empty)
    first `shouldBe` ""
    snd (tick one) `shouldBe` "a"

  it "keeps what is not due" $
    contents (fst (tick (bury 3 'b' (bury 1 'a' empty)))) `shouldBe` "b"
