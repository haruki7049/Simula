-- | The keys which the tests type: the game takes them from its file (inject-keys of SIMULA_DEBUG).
module Simula.E2E.Keys
  ( meta,
    ctrl,
    keyM,
    keyP,
    keyO,
    keyW,
    keyE,
    keyV,
    keyT,
    keyS,
    keyA,
    keyEnter,
    keyF,
    keyX,
    keyDigit,
    typeKeys,
  )
where

import Control.Concurrent (threadDelay)
import Simula.E2E.Game (Simula (..))
import System.FilePath ((</>))

-- | The codes of @linux/input-event-codes.h@.
meta, ctrl, keyM, keyP, keyO, keyW, keyE, keyV, keyT, keyS, keyA, keyEnter :: Int
meta = 125
ctrl = 29
keyM = 50
keyP = 25
keyO = 24
keyW = 17
keyE = 18
keyV = 47
keyT = 20
keyS = 31
keyA = 30
keyEnter = 28

-- | The code of the key of a digit from 1 to 9.
keyDigit :: Int -> Int
keyDigit n = n + 1

keyF, keyX :: Int
keyF = 33
keyX = 45

-- | Types the chords, one after the other: the keys of a chord go down in order, and up in the
-- opposite order. The game takes the lines which are added to its file.
typeKeys :: Simula -> [[Int]] -> IO ()
typeKeys simula chords = do
  appendFile (runtimeDir simula </> "keys.txt") (concatMap chord chords)
  threadDelay (300 * 1000)
  where
    chord keys = unlines ([show k ++ " 1" | k <- keys] ++ [show k ++ " 0" | k <- reverse keys])
