-- | The keys which a file gives to the compositor (the entry @inject-keys=PATH@ of
-- @SIMULA_DEBUG@), so that a test types without a keyboard: no seat and no device are needed.
-- A line of the file is an evdev code of @linux/input-event-codes.h@ and @1@ (down) or @0@
-- (up), like @125 1@ for Meta going down. The file may grow while the game runs; each line is
-- handed over once, when it is whole.
module Simula.Wayland.Inject
  ( parseKeys,
    fresh,
  )
where

import Data.Word (Word32)

-- | The keys of the lines: a line which is not a code and 0 or 1 is left out.
parseKeys :: String -> [(Word32, Bool)]
parseKeys = concatMap key . lines
  where
    key line = case words line of
      [code, state]
        | not (null code),
          all (`elem` ['0' .. '9']) code,
          state `elem` ["0", "1"] ->
            [(read code, state == "1")]
      _ -> []

-- | The keys of the lines which are whole (they end with a new line) and which have not been
-- handed over yet, given how many whole lines have been, and how many have been after these.
fresh :: Int -> String -> ([(Word32, Bool)], Int)
fresh handed contents = (parseKeys (unlines (drop handed whole)), length whole)
  where
    whole = lines (reverse (dropWhile (/= '\n') (reverse contents)))
