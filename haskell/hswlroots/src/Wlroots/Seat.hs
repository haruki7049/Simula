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

    -- * The cursor which a client asks for
    CursorRequest,
    seatRequestSetCursor,
    cursorRequestSurface,
    cursorRequestHotspot,
    cursorRequestAllowed,

    -- * The selection (the clipboard)
    SelectionRequest,
    seatRequestSetSelection,
    selectionObey,
    selectionReadText,
    ReadResult (..),
    selectionReadChunk,
    selectionClose,
    selectionOfferText,

    -- * Drag and drop
    DragRequest,
    seatRequestStartDrag,
    dragObey,
    dragRequestIcon,
    seatDragging,
  )
where

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bits ((.|.))
import Data.Word (Word32, Word8)
import Foreign.C.String (CString, CStringLen, withCString)
import Foreign.C.Types (CChar, CDouble (..), CInt (..), CLong (..), CSize (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import Wlroots.Compositor (Surface)
import Wlroots.Wayland (Display, Signal)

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

-- The cursor which a client asks for ----------------------------------------------

-- | @struct wlr_seat_pointer_request_set_cursor_event@, the request of a client to
-- show a surface as the cursor while the pointer is over its windows.
data CursorRequest

foreign import ccall unsafe "hswlr_seat_request_set_cursor"
  c_seatRequestSetCursor :: Ptr Seat -> IO (Ptr (Signal CursorRequest))

-- | Emitted with a 'CursorRequest' when a client asks for a cursor. Check
-- 'cursorRequestAllowed' before obeying.
seatRequestSetCursor :: (MonadIO m) => Ptr Seat -> m (Ptr (Signal CursorRequest))
seatRequestSetCursor a = liftIO (c_seatRequestSetCursor a)

foreign import ccall unsafe "hswlr_cursor_request_surface"
  c_cursorRequestSurface :: Ptr CursorRequest -> IO (Ptr Surface)

-- | The surface to show as the cursor, or Nothing to hide the cursor.
cursorRequestSurface :: (MonadIO m) => Ptr CursorRequest -> m (Maybe (Ptr Surface))
cursorRequestSurface request = liftIO $ do
  surface <- c_cursorRequestSurface request
  pure (if surface == nullPtr then Nothing else Just surface)

foreign import ccall unsafe "hswlr_cursor_request_hotspot"
  c_cursorRequestHotspot :: Ptr CursorRequest -> Ptr CInt -> Ptr CInt -> IO ()

-- | The point of the cursor surface which is at the position of the pointer, in
-- the coordinates of that surface.
cursorRequestHotspot :: (MonadIO m) => Ptr CursorRequest -> m (Int, Int)
cursorRequestHotspot request = liftIO $ alloca $ \x -> alloca $ \y -> do
  c_cursorRequestHotspot request x y
  px <- peek x
  py <- peek y
  pure (fromIntegral px, fromIntegral py)

foreign import ccall unsafe "hswlr_cursor_request_allowed"
  c_cursorRequestAllowed :: Ptr Seat -> Ptr CursorRequest -> IO CInt

-- | Whether the request comes from the client which has the pointer. A request of
-- another client has to be ignored.
cursorRequestAllowed :: (MonadIO m) => Ptr Seat -> Ptr CursorRequest -> m Bool
cursorRequestAllowed seat request = liftIO $ (/= 0) <$> c_cursorRequestAllowed seat request

-- The selection ---------------------------------------------------------------------

-- | @struct wlr_seat_request_set_selection_event@, the request of a client to make
-- what it offers the selection of the seat, which is what a copy is.
data SelectionRequest

foreign import ccall unsafe "hswlr_seat_request_set_selection"
  c_seatRequestSetSelection :: Ptr Seat -> IO (Ptr (Signal SelectionRequest))

-- | Emitted with a 'SelectionRequest' when a client copies. Nothing is copied until the
-- compositor obeys it with 'selectionObey'.
seatRequestSetSelection :: (MonadIO m) => Ptr Seat -> m (Ptr (Signal SelectionRequest))
seatRequestSetSelection a = liftIO (c_seatRequestSetSelection a)

foreign import ccall unsafe "hswlr_selection_obey"
  c_selectionObey :: Ptr Seat -> Ptr SelectionRequest -> IO ()

-- | Makes what the client offered the selection of the seat. The client which has the
-- keyboard focus is told of it, and so is each client which gets the focus later, which
-- is how a paste reaches another client. A request without a source clears the selection.
selectionObey :: (MonadIO m) => Ptr Seat -> Ptr SelectionRequest -> m ()
selectionObey seat request = liftIO (c_selectionObey seat request)

foreign import ccall unsafe "hswlr_selection_read_text"
  c_selectionReadText :: Ptr SelectionRequest -> IO CInt

-- | Asks the client which copies for the text it offers, and gives the file descriptor it
-- is written to, or Nothing when the copy has no text (or clears the selection). The
-- descriptor does not block: read it with 'selectionReadChunk' while the frames go by,
-- since the client writes only once the compositor has flushed to it, and close it with
-- 'selectionClose'.
selectionReadText :: (MonadIO m) => Ptr SelectionRequest -> m (Maybe CInt)
selectionReadText request = liftIO $ do
  fd <- c_selectionReadText request
  pure (if fd < 0 then Nothing else Just fd)

-- | What a read of the text of a copy gave.
data ReadResult
  = -- | This many bytes were read
    ReadSome Int
  | -- | The client has written everything and closed its end
    ReadDone
  | -- | Nothing yet
    ReadWaiting
  | ReadFailed
  deriving (Eq, Show)

foreign import ccall unsafe "hswlr_read_chunk"
  c_readChunk :: CInt -> Ptr Word8 -> CSize -> IO CLong

selectionReadChunk :: (MonadIO m) => CInt -> Ptr Word8 -> Int -> m ReadResult
selectionReadChunk fd buffer size = liftIO $ do
  n <- c_readChunk fd buffer (fromIntegral size)
  pure $ case n of
    -1 -> ReadWaiting
    -2 -> ReadFailed
    0 -> ReadDone
    _ -> ReadSome (fromIntegral n)

foreign import ccall unsafe "hswlr_close_fd"
  c_closeFd :: CInt -> IO ()

selectionClose :: (MonadIO m) => CInt -> m ()
selectionClose fd = liftIO (c_closeFd fd)

foreign import ccall unsafe "hswlr_selection_offer_text"
  c_selectionOfferText :: Ptr Seat -> Ptr CChar -> CSize -> IO CInt

-- | Makes UTF-8 text the selection of the seat, as a copy of the compositor itself, so that
-- the clients can paste it. Returns whether it worked.
selectionOfferText :: (MonadIO m) => Ptr Seat -> CStringLen -> m Bool
selectionOfferText seat (text, size) =
  liftIO $ (== 0) <$> c_selectionOfferText seat (castPtr text) (fromIntegral size)

-- Drag and drop ----------------------------------------------------------------------

-- | @struct wlr_seat_request_start_drag_event@, the request of a client to start a drag
-- with the button which it holds down.
data DragRequest

foreign import ccall unsafe "hswlr_seat_request_start_drag"
  c_seatRequestStartDrag :: Ptr Seat -> IO (Ptr (Signal DragRequest))

-- | Emitted with a 'DragRequest' when a client starts a drag. Nothing is dragged until the
-- compositor obeys it with 'dragObey'.
seatRequestStartDrag :: (MonadIO m) => Ptr Seat -> m (Ptr (Signal DragRequest))
seatRequestStartDrag a = liftIO (c_seatRequestStartDrag a)

foreign import ccall unsafe "hswlr_drag_obey"
  c_dragObey :: Ptr Seat -> Ptr DragRequest -> IO CInt

-- | Starts the drag, and tells whether it started. It does only if the client asks with the
-- serial of a press of a button which it was sent; any other request is refused, and the
-- source of the drag is told that it was cancelled. From then on the pointer carries the
-- drag: the windows it enters are offered what is dragged, and letting go of the button drops it.
dragObey :: (MonadIO m) => Ptr Seat -> Ptr DragRequest -> m Bool
dragObey seat request = liftIO ((/= 0) <$> c_dragObey seat request)

foreign import ccall unsafe "hswlr_seat_dragging"
  c_seatDragging :: Ptr Seat -> IO CInt

-- | Whether a drag is going on, which the pointer carries.
seatDragging :: (MonadIO m) => Ptr Seat -> m Bool
seatDragging seat = liftIO ((/= 0) <$> c_seatDragging seat)

foreign import ccall unsafe "hswlr_drag_request_icon"
  c_dragRequestIcon :: Ptr DragRequest -> IO (Ptr Surface)

-- | The surface of the icon which the client of the drag gave it to be drawn at the pointer, if it
-- gave one.
dragRequestIcon :: (MonadIO m) => Ptr DragRequest -> m (Maybe (Ptr Surface))
dragRequestIcon request = liftIO $ do
  surface <- c_dragRequestIcon request
  pure (if surface == nullPtr then Nothing else Just surface)
