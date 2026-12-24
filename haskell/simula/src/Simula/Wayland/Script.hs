-- | What the debugging entry @button@ of @SIMULA_DEBUG@ has the compositor do by itself: press
-- the left button, and let go of it, at times counted from the first time the pointer is over a
-- window. What it does is in "Simula.Wayland"; here is when.
module Simula.Wayland.Script
  ( Script (..),
    fromButton,
    begin,
    due,
  )
where

import Data.Maybe (isNothing)
import Data.Word (Word32)

-- | What the entry has yet to do.
data Script = Script
  { -- | The milliseconds after 'scriptBase' at which the left button is pressed (True) or let go
    -- of (False), the first first
    scriptedButton :: [(Word32, Bool)],
    -- | The milliseconds of the clock at which the pointer first entered a window, which the times
    -- of 'scriptedButton' are counted from
    scriptBase :: Maybe Word32
  }
  deriving (Eq, Show)

-- | The script of the entry: when the button is pressed and let go of, in milliseconds after the
-- pointer first enters a window. Nothing to do without the entry.
fromButton :: Maybe (Int, Int) -> Script
fromButton (Just (pressed, released)) = Script [(fromIntegral pressed, True), (fromIntegral released, False)] Nothing
fromButton Nothing = Script [] Nothing

-- | The times are counted from the first time the pointer is over a window: given the milliseconds
-- of the clock, and whether the pointer is over one.
begin :: Word32 -> Bool -> Script -> Script
begin now hovering script
  | isNothing (scriptBase script) && not (null (scriptedButton script)) && hovering = script {scriptBase = Just now}
  | otherwise = script

-- | The next thing to do, if its time has come, given the milliseconds of the clock: whether the
-- button is pressed or let go of, and the script which is left.
due :: Word32 -> Script -> Maybe (Bool, Script)
due now (Script ((at, pressed) : rest) (Just base))
  | now >= base + at = Just (pressed, Script rest (Just base))
due _ _ = Nothing
