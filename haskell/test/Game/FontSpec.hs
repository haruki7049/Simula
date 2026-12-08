module Game.FontSpec (spec) where

import Game.Font (Cell (..), columns, layout, rows)
import Test.Hspec

spec :: Spec
spec = do
  describe "columns" $ do
    it "is zero for the empty word" $
      columns "" `shouldBe` 0
    it "is the width of a single glyph for one letter" $
      columns "H" `shouldBe` 5
    it "adds one column of spacing between letters" $
      columns "HELLO" `shouldBe` 29

  describe "rows" $
    it "is the height of a glyph" $
      rows `shouldBe` 7

  describe "layout" $ do
    it "is empty for the empty word" $
      layout "" `shouldBe` []
    it "is empty for unknown characters" $
      layout "?" `shouldBe` []
    it "lights 17 pixels for the letter H" $
      length (layout "H") `shouldBe` 17
    it "lights the left and the right bar of H" $ do
      let cells = layout "H"
      all (`elem` cells) [Cell 0 row | row <- [0 .. 6]] `shouldBe` True
      all (`elem` cells) [Cell 4 row | row <- [0 .. 6]] `shouldBe` True
    it "leaves the pixels beside the bar of H dark" $
      Cell 2 0 `shouldNotSatisfy` (`elem` layout "H")
    it "shifts the next letter by the glyph width and the spacing" $
      map (\(Cell c r) -> Cell (c + 6) r) (layout "H")
        `shouldBe` filter (\(Cell c _) -> c >= 6) (layout "HH")
    it "keeps every cell inside the word" $
      all
        (\(Cell c r) -> c >= 0 && c < columns "HELLO" && r >= 0 && r < rows)
        (layout "HELLO")
        `shouldBe` True
