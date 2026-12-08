{-# LANGUAGE ForeignFunctionInterface #-}

-- | The seat, which gives the clients the pointer and the keyboard. The input
-- does not come from devices: the compositor feeds it in.
module Wlroots.Seat
  ( Seat,
    seatCreate,
    seatSetCapabilities,
    Capability (..),

    -- * Pointer
    pointerNotifyEnter,
    pointerNotifyMotion,
    pointerNotifyButton,
    pointerNotifyAxis,
    pointerNotifyFrame,
    pointerClearFocus,

    -- * Keyboard
    Keyboard,
    keyboardCreate,
    keyboardDestroy,
    keyboardKey,
    keyboardEnter,
    keyboardClearFocus,
  )
where

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bits ((.|.))
import Data.Word (Word32)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CDouble (..), CInt (..))
import Foreign.Ptr (Ptr)
import Wlroots.Compositor (Surface)
import Wlroots.Wayland (Display)

-- | @struct wlr_seat@
data Seat

-- | The keyboard which the compositor drives. It has the default keymap.
data Keyboard

data Capability = HasPointer | HasKeyboard
  deriving (Eq, Show)

foreign import ccall unsafe "wlr_seat_create"
  c_seatCreate :: Ptr Display -> CString -> IO (Ptr Seat)

-- | The seat is destroyed together with the display.
seatCreate :: (MonadIO m) => Ptr Display -> String -> m (Ptr Seat)
seatCreate display name = liftIO $ withCString name (c_seatCreate display)

foreign import ccall unsafe "wlr_seat_set_capabilities"
  c_seatSetCapabilities :: Ptr Seat -> Word32 -> IO ()

seatSetCapabilities :: (MonadIO m) => Ptr Seat -> [Capability] -> m ()
seatSetCapabilities seat capabilities =
  liftIO $
    c_seatSetCapabilities seat (foldr ((.|.) . bit) 0 capabilities)
  where
    -- WL_SEAT_CAPABILITY_POINTER and WL_SEAT_CAPABILITY_KEYBOARD
    bit HasPointer = 1
    bit HasKeyboard = 2

-- Pointer -----------------------------------------------------------------------

-- | Moves the pointer onto the surface, at the position in surface coordinates.
foreign import ccall unsafe "wlr_seat_pointer_notify_enter"
  c_pointerNotifyEnter :: Ptr Seat -> Ptr Surface -> CDouble -> CDouble -> IO ()

pointerNotifyEnter :: (MonadIO m) => Ptr Seat -> Ptr Surface -> Double -> Double -> m ()
pointerNotifyEnter seat surface x y =
  liftIO $
    c_pointerNotifyEnter seat surface (CDouble x) (CDouble y)

foreign import ccall unsafe "wlr_seat_pointer_notify_motion"
  c_pointerNotifyMotion :: Ptr Seat -> Word32 -> CDouble -> CDouble -> IO ()

-- | Moves the pointer on the surface which has it, given the time in
-- milliseconds.
pointerNotifyMotion :: (MonadIO m) => Ptr Seat -> Word32 -> Double -> Double -> m ()
pointerNotifyMotion seat time x y = liftIO $ c_pointerNotifyMotion seat time (CDouble x) (CDouble y)

foreign import ccall unsafe "wlr_seat_pointer_notify_button"
  c_pointerNotifyButton :: Ptr Seat -> Word32 -> Word32 -> CInt -> IO Word32

-- | Presses or releases the button, given as the Linux code (@BTN_LEFT@ is
-- 0x110).
pointerNotifyButton :: (MonadIO m) => Ptr Seat -> Word32 -> Word32 -> Bool -> m ()
pointerNotifyButton seat time button pressed =
  liftIO $
    void (c_pointerNotifyButton seat time button (if pressed then 1 else 0))

foreign import ccall unsafe "wlr_seat_pointer_notify_axis"
  c_pointerNotifyAxis ::
    Ptr Seat -> Word32 -> CInt -> CDouble -> Int -> CInt -> CInt -> IO ()

-- | Scrolls, vertically or horizontally, by a value and the number of steps of a
-- wheel. wlroots wants the steps in units of 1/120 of a step, which this function
-- applies; with a smaller unit it would swallow the event.
pointerNotifyAxis :: (MonadIO m) => Ptr Seat -> Word32 -> Bool -> Double -> Int -> m ()
pointerNotifyAxis seat time vertical value steps =
  liftIO $
    -- The source is a wheel, and the direction is not inverted.
    c_pointerNotifyAxis seat time (if vertical then 0 else 1) (CDouble value) (steps * 120) 0 0

foreign import ccall unsafe "wlr_seat_pointer_notify_frame"
  c_pointerNotifyFrame :: Ptr Seat -> IO ()

-- | Ends a group of pointer events.
pointerNotifyFrame :: (MonadIO m) => Ptr Seat -> m ()
pointerNotifyFrame a = liftIO (c_pointerNotifyFrame a)

foreign import ccall unsafe "wlr_seat_pointer_clear_focus"
  c_pointerClearFocus :: Ptr Seat -> IO ()

pointerClearFocus :: (MonadIO m) => Ptr Seat -> m ()
pointerClearFocus a = liftIO (c_pointerClearFocus a)

-- Keyboard ----------------------------------------------------------------------

foreign import ccall unsafe "hswlr_keyboard_create"
  c_keyboardCreate :: Ptr Seat -> IO (Ptr Keyboard)

-- | Creates the keyboard and makes it the one of the seat. Destroy it before the
-- display.
keyboardCreate :: (MonadIO m) => Ptr Seat -> m (Ptr Keyboard)
keyboardCreate a = liftIO (c_keyboardCreate a)

foreign import ccall unsafe "hswlr_keyboard_destroy"
  c_keyboardDestroy :: Ptr Keyboard -> IO ()

keyboardDestroy :: (MonadIO m) => Ptr Keyboard -> m ()
keyboardDestroy a = liftIO (c_keyboardDestroy a)

foreign import ccall unsafe "hswlr_keyboard_key"
  c_keyboardKey :: Ptr Keyboard -> Word32 -> Word32 -> CInt -> IO ()

-- | Presses or releases the key, given as the Linux code (@KEY_A@ is 30), with
-- the time in milliseconds. The keymap turns it into modifiers and symbols.
keyboardKey :: (MonadIO m) => Ptr Keyboard -> Word32 -> Word32 -> Bool -> m ()
keyboardKey keyboard time code pressed =
  liftIO $
    c_keyboardKey keyboard time code (if pressed then 1 else 0)

foreign import ccall unsafe "hswlr_keyboard_enter"
  c_keyboardEnter :: Ptr Keyboard -> Ptr Surface -> IO ()

-- | Gives the keyboard focus to the surface.
keyboardEnter :: (MonadIO m) => Ptr Keyboard -> Ptr Surface -> m ()
keyboardEnter a b = liftIO (c_keyboardEnter a b)

foreign import ccall unsafe "wlr_seat_keyboard_notify_clear_focus"
  c_keyboardClearFocus :: Ptr Seat -> IO ()

keyboardClearFocus :: (MonadIO m) => Ptr Seat -> m ()
keyboardClearFocus a = liftIO (c_keyboardClearFocus a)
