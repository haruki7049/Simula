-- | A 5x7 bitmap font with just the letters of HELLO.
module Game.Font
  ( Cell (..),
    layout,
    columns,
    rows,
  )
where

-- | A lit pixel, counted from the top left corner of the whole word.
data Cell = Cell
  { cellColumn :: Int,
    cellRow :: Int
  }
  deriving (Eq, Show)

glyphWidth, glyphSpacing, rows :: Int
glyphWidth = 5
glyphSpacing = 1
rows = 7

-- | Width of the word in pixels of the font.
columns :: String -> Int
columns word = max 0 (length word * (glyphWidth + glyphSpacing) - glyphSpacing)

layout :: String -> [Cell]
layout word =
  [ Cell (index * (glyphWidth + glyphSpacing) + column) row
  | (index, letter) <- zip [0 ..] word,
    (row, line) <- zip [0 ..] (glyph letter),
    (column, pixel) <- zip [0 ..] line,
    pixel == '#'
  ]

-- | Unknown characters are blank.
glyph :: Char -> [String]
glyph 'H' =
  [ "#...#",
    "#...#",
    "#...#",
    "#####",
    "#...#",
    "#...#",
    "#...#"
  ]
glyph 'E' =
  [ "#####",
    "#....",
    "#....",
    "####.",
    "#....",
    "#....",
    "#####"
  ]
glyph 'L' =
  [ "#....",
    "#....",
    "#....",
    "#....",
    "#....",
    "#....",
    "#####"
  ]
glyph 'O' =
  [ ".###.",
    "#...#",
    "#...#",
    "#...#",
    "#...#",
    "#...#",
    ".###."
  ]
glyph _ = []
