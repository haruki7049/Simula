{-# LANGUAGE CApiFFI #-}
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
    keyboardSetGrab,
    seatForwardKey,
    seatForwardModifiers,
    seatHideModifiers,
    seatShowModifiers,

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

#include <fcntl.h>
#include <poll.h>
#include <wlr/interfaces/wlr_keyboard.h>
#include <wlr/types/wlr_data_device.h>
#include <wlr/types/wlr_input_method_v2.h>
#include <wlr/types/wlr_keyboard.h>
#include <wlr/types/wlr_seat.h>
#include <xkbcommon/xkbcommon.h>

import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bits ((.|.))
import Data.Int (Int32)
import Data.Word (Word32, Word8)
import Foreign.C.Error (eAGAIN, eINTR, getErrno)
import Foreign.C.String (CString, CStringLen, newCString, peekCString, withCString)
import Foreign.C.Types (CBool (..), CDouble (..), CInt (..), CLong (..), CShort (..), CSize (..), CULong (..))
import Foreign.Marshal.Alloc (allocaBytes, callocBytes, free, mallocBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Marshal.Utils (copyBytes, fillBytes)
import Foreign.Ptr (FunPtr, Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import System.IO.Unsafe (unsafePerformIO)
import Wlroots.Compositor (Surface)
import Wlroots.Internal (containerOf, guarded)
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

-- Safe: a change of the capabilities sends events to the clients, and may destroy what they hold.
foreign import ccall safe "wlr_seat_set_capabilities"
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
--
-- Safe: while a drag goes on, the grab of the seat handles these, and it ends the drag and
-- destroys its icon, whose surface signals are heard by Haskell.

-- | Moves the pointer onto the surface, at the position in surface coordinates.
foreign import ccall safe "wlr_seat_pointer_notify_enter"
  c_pointerNotifyEnter :: Ptr Seat -> Ptr Surface -> CDouble -> CDouble -> IO ()

pointerNotifyEnter :: (MonadIO m) => Ptr Seat -> Ptr Surface -> Double -> Double -> m ()
pointerNotifyEnter seat surface x y =
  liftIO $
    c_pointerNotifyEnter seat surface (CDouble x) (CDouble y)

foreign import ccall safe "wlr_seat_pointer_notify_motion"
  c_pointerNotifyMotion :: Ptr Seat -> Word32 -> CDouble -> CDouble -> IO ()

-- | Moves the pointer on the surface which has it, given the time in
-- milliseconds.
pointerNotifyMotion :: (MonadIO m) => Ptr Seat -> Word32 -> Double -> Double -> m ()
pointerNotifyMotion seat time x y = liftIO $ c_pointerNotifyMotion seat time (CDouble x) (CDouble y)

foreign import ccall safe "wlr_seat_pointer_notify_button"
  c_pointerNotifyButton :: Ptr Seat -> Word32 -> Word32 -> CInt -> IO Word32

-- | Presses or releases the button, given as the Linux code (@BTN_LEFT@ is
-- 0x110).
pointerNotifyButton :: (MonadIO m) => Ptr Seat -> Word32 -> Word32 -> Bool -> m ()
pointerNotifyButton seat time button pressed =
  liftIO $
    void (c_pointerNotifyButton seat time button (if pressed then 1 else 0))

foreign import ccall safe "wlr_seat_pointer_notify_axis"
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

foreign import ccall safe "wlr_seat_pointer_notify_frame"
  c_pointerNotifyFrame :: Ptr Seat -> IO ()

-- | Ends a group of pointer events.
pointerNotifyFrame :: (MonadIO m) => Ptr Seat -> m ()
pointerNotifyFrame a = liftIO (c_pointerNotifyFrame a)

foreign import ccall safe "wlr_seat_pointer_notify_clear_focus"
  c_pointerClearFocus :: Ptr Seat -> IO ()

-- | Takes the pointer off every surface. It goes through the grab of the seat, so a drag which goes
-- on leaves its window too, and is not dropped there when the button is let go of.
pointerClearFocus :: (MonadIO m) => Ptr Seat -> m ()
pointerClearFocus a = liftIO (c_pointerClearFocus a)

-- Keyboard ----------------------------------------------------------------------

-- | @wl_notify_func_t@
type Notify = Ptr () -> Ptr () -> IO ()

foreign import ccall "wrapper"
  wrapNotify :: Notify -> IO (FunPtr Notify)

foreign import capi unsafe "wayland-server-core.h wl_signal_add"
  c_signalAdd :: Ptr () -> Ptr () -> IO ()

foreign import capi unsafe "wayland-server-core.h wl_list_remove"
  c_listRemove :: Ptr () -> IO ()

foreign import capi safe "wlr/types/wlr_seat.h wlr_seat_set_keyboard"
  c_seatSetKeyboard :: Ptr Seat -> Ptr () -> IO ()

foreign import capi safe "wlr/types/wlr_seat.h wlr_seat_keyboard_notify_key"
  c_seatKeyboardNotifyKey :: Ptr Seat -> Word32 -> Word32 -> Word32 -> IO ()

foreign import capi safe "wlr/types/wlr_seat.h wlr_seat_keyboard_notify_modifiers"
  c_seatKeyboardNotifyModifiers :: Ptr Seat -> Ptr () -> IO ()

foreign import capi safe "wlr/types/wlr_seat.h wlr_seat_keyboard_notify_enter"
  c_seatKeyboardNotifyEnter :: Ptr Seat -> Ptr Surface -> Ptr Word32 -> CSize -> Ptr () -> IO ()

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_keyboard_grab_v2_send_key"
  c_grabSendKey :: Ptr () -> Word32 -> Word32 -> Word32 -> IO ()

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_keyboard_grab_v2_send_modifiers"
  c_grabSendModifiers :: Ptr () -> Ptr () -> IO ()

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_keyboard_grab_v2_set_keyboard"
  c_grabSetKeyboard :: Ptr () -> Ptr () -> IO ()

foreign import capi unsafe "wlr/interfaces/wlr_keyboard.h wlr_keyboard_init"
  c_keyboardInit :: Ptr () -> Ptr () -> CString -> IO ()

-- Safe: it emits the signal of the key, which the listeners of the keyboard hear.
foreign import capi safe "wlr/interfaces/wlr_keyboard.h wlr_keyboard_notify_key"
  c_keyboardNotifyKey :: Ptr () -> Ptr () -> IO ()

foreign import capi safe "wlr/interfaces/wlr_keyboard.h wlr_keyboard_finish"
  c_keyboardFinish :: Ptr () -> IO ()

foreign import capi safe "wlr/types/wlr_keyboard.h wlr_keyboard_set_keymap"
  c_keyboardSetKeymap :: Ptr () -> Ptr () -> IO CBool

foreign import capi safe "wlr/types/wlr_keyboard.h wlr_keyboard_set_repeat_info"
  c_keyboardSetRepeatInfo :: Ptr () -> Int -> Int -> IO ()

foreign import capi unsafe "xkbcommon/xkbcommon.h xkb_context_new"
  c_xkbContextNew :: CInt -> IO (Ptr ())

foreign import capi unsafe "xkbcommon/xkbcommon.h xkb_context_unref"
  c_xkbContextUnref :: Ptr () -> IO ()

foreign import capi unsafe "xkbcommon/xkbcommon.h xkb_keymap_new_from_names"
  c_xkbKeymapNewFromNames :: Ptr () -> Ptr () -> CInt -> IO (Ptr ())

foreign import capi unsafe "xkbcommon/xkbcommon.h xkb_keymap_unref"
  c_xkbKeymapUnref :: Ptr () -> IO ()

-- | The memory of a keyboard which the compositor drives: the @struct wlr_keyboard@ at the
-- start (so that the pointer of a keyboard is the pointer of that struct), then the seat, and the
-- listeners on its key and modifiers signals, which the callbacks find the keyboard by.
keyboardSeat, keyboardKeyListener, keyboardModifiersListener, keyboardGrab, keyboardSize :: Int
keyboardSeat = (#{size struct wlr_keyboard} + 15) `div` 16 * 16
keyboardKeyListener = keyboardSeat + 16
keyboardModifiersListener = keyboardKeyListener + #{size struct wl_listener}
-- The grab of the keyboard by the input method, if there is one (see 'keyboardSetGrab')
keyboardGrab = keyboardModifiersListener + #{size struct wl_listener}
keyboardSize = keyboardGrab + 16

-- | A keyboard which feeds the seat: its key goes to the client with the keyboard focus. Made
-- once, and never freed, with the callbacks below, as the same for every keyboard.
{-# NOINLINE keyboardImpl #-}
keyboardImpl :: Ptr ()
keyboardImpl = unsafePerformIO $ do
  impl <- callocBytes #{size struct wlr_keyboard_impl}
  name <- newCString "hswlroots-keyboard"
  pokeByteOff impl #{offset struct wlr_keyboard_impl, name} name
  pure impl

{-# NOINLINE onKey #-}
onKey :: FunPtr Notify
onKey = unsafePerformIO $ wrapNotify $ \listener event -> guarded "keyboard key" () $ do
  let keyboard = containerOf listener keyboardKeyListener :: Ptr ()
  seat <- peekByteOff keyboard keyboardSeat :: IO (Ptr Seat)
  time <- peekByteOff event #{offset struct wlr_keyboard_key_event, time_msec} :: IO Word32
  code <- peekByteOff event #{offset struct wlr_keyboard_key_event, keycode} :: IO Word32
  state <- peekByteOff event #{offset struct wlr_keyboard_key_event, state} :: IO Word32
  grab <- peekByteOff keyboard keyboardGrab :: IO (Ptr ())
  if grab /= nullPtr
    then do
      -- The input method hears of the key first, and gives it back through a virtual keyboard if it
      -- does not use it
      c_grabSetKeyboard grab keyboard
      c_grabSendKey grab time code state
    else do
      c_seatSetKeyboard seat keyboard
      c_seatKeyboardNotifyKey seat time code state

{-# NOINLINE onModifiers #-}
onModifiers :: FunPtr Notify
onModifiers = unsafePerformIO $ wrapNotify $ \listener _ -> guarded "keyboard modifiers" () $ do
  let keyboard = containerOf listener keyboardModifiersListener :: Ptr ()
  seat <- peekByteOff keyboard keyboardSeat :: IO (Ptr Seat)
  grab <- peekByteOff keyboard keyboardGrab :: IO (Ptr ())
  if grab /= nullPtr
    then do
      c_grabSetKeyboard grab keyboard
      c_grabSendModifiers grab (keyboard `plusPtr` #{offset struct wlr_keyboard, modifiers})
    else do
      c_seatSetKeyboard seat keyboard
      c_seatKeyboardNotifyModifiers seat (keyboard `plusPtr` #{offset struct wlr_keyboard, modifiers})

-- | Creates the keyboard, with the default keymap, and makes it the one of the seat. Destroy
-- it before the display.
keyboardCreate :: (MonadIO m) => Ptr Seat -> m (Ptr Keyboard)
keyboardCreate seat = liftIO $ do
  context <- c_xkbContextNew #{const XKB_CONTEXT_NO_FLAGS}
  keymap <- if context == nullPtr then pure nullPtr else c_xkbKeymapNewFromNames context nullPtr #{const XKB_KEYMAP_COMPILE_NO_FLAGS}
  if keymap == nullPtr
    then do
      when (context /= nullPtr) $ c_xkbContextUnref context
      pure nullPtr
    else do
      keyboard <- callocBytes keyboardSize :: IO (Ptr ())
      name <- peekByteOff keyboardImpl #{offset struct wlr_keyboard_impl, name} :: IO CString
      c_keyboardInit keyboard keyboardImpl name
      _ <- c_keyboardSetKeymap keyboard keymap
      c_keyboardSetRepeatInfo keyboard 25 600
      c_xkbKeymapUnref keymap
      c_xkbContextUnref context
      pokeByteOff keyboard keyboardSeat seat
      pokeByteOff keyboard (keyboardKeyListener + #{offset struct wl_listener, notify}) onKey
      c_signalAdd (keyboard `plusPtr` #{offset struct wlr_keyboard, events.key}) (keyboard `plusPtr` keyboardKeyListener)
      pokeByteOff keyboard (keyboardModifiersListener + #{offset struct wl_listener, notify}) onModifiers
      c_signalAdd (keyboard `plusPtr` #{offset struct wlr_keyboard, events.modifiers}) (keyboard `plusPtr` keyboardModifiersListener)
      c_seatSetKeyboard seat keyboard
      pure (castPtr keyboard)

keyboardDestroy :: (MonadIO m) => Ptr Keyboard -> m ()
keyboardDestroy keyboard = liftIO $ do
  let memory = castPtr keyboard :: Ptr ()
  c_listRemove (memory `plusPtr` keyboardKeyListener)
  c_listRemove (memory `plusPtr` keyboardModifiersListener)
  c_keyboardFinish memory
  free memory

-- | Presses or releases the key, given as the Linux code (@KEY_A@ is 30), with
-- the time in milliseconds. The keymap turns it into modifiers and symbols.
keyboardKey :: (MonadIO m) => Ptr Keyboard -> Word32 -> Word32 -> Bool -> m ()
keyboardKey keyboard time code pressed = liftIO $
  allocaBytes #{size struct wlr_keyboard_key_event} $ \event -> do
    fillBytes event 0 #{size struct wlr_keyboard_key_event}
    pokeByteOff event #{offset struct wlr_keyboard_key_event, time_msec} time
    pokeByteOff event #{offset struct wlr_keyboard_key_event, keycode} code
    pokeByteOff event #{offset struct wlr_keyboard_key_event, update_state} (1 :: CBool)
    pokeByteOff event #{offset struct wlr_keyboard_key_event, state} (if pressed then #{const WL_KEYBOARD_KEY_STATE_PRESSED} else #{const WL_KEYBOARD_KEY_STATE_RELEASED} :: Word32)
    c_keyboardNotifyKey (castPtr keyboard) event

-- | Gives the keyboard focus to the surface.
keyboardEnter :: (MonadIO m) => Ptr Keyboard -> Ptr Surface -> m ()
keyboardEnter keyboard surface = liftIO $ do
  let memory = castPtr keyboard :: Ptr ()
  seat <- peekByteOff memory keyboardSeat :: IO (Ptr Seat)
  c_seatSetKeyboard seat memory
  -- keycodes is an array inside of the struct, not a pointer
  count <- peekByteOff memory #{offset struct wlr_keyboard, num_keycodes} :: IO CSize
  c_seatKeyboardNotifyEnter seat surface (memory `plusPtr` #{offset struct wlr_keyboard, keycodes}) count (memory `plusPtr` #{offset struct wlr_keyboard, modifiers})

foreign import ccall safe "wlr_seat_keyboard_notify_clear_focus"
  c_keyboardClearFocus :: Ptr Seat -> IO ()

keyboardClearFocus :: (MonadIO m) => Ptr Seat -> m ()
keyboardClearFocus a = liftIO (c_keyboardClearFocus a)

-- | Sends the keys of the keyboard to the grab of an input method (a @struct
-- wlr_input_method_keyboard_grab_v2@) instead of the client with the focus, and the modifiers with
-- them; a null pointer puts it back. The input method gives back the keys which it does not use
-- through a virtual keyboard, which 'seatForwardKey' hands to the client.
keyboardSetGrab :: (MonadIO m) => Ptr Keyboard -> Ptr () -> m ()
keyboardSetGrab keyboard grab = liftIO $ pokeByteOff (castPtr keyboard :: Ptr ()) keyboardGrab grab

-- | Hands a key of another keyboard (a virtual one, whose @struct wlr_keyboard@ it is given) to the
-- client with the focus: the time in milliseconds, the Linux code, and whether it is pressed.
seatForwardKey :: (MonadIO m) => Ptr Seat -> Ptr () -> Word32 -> Word32 -> Bool -> m ()
seatForwardKey seat keyboard time code pressed = liftIO $ do
  c_seatSetKeyboard seat keyboard
  c_seatKeyboardNotifyKey seat time code (if pressed then #{const WL_KEYBOARD_KEY_STATE_PRESSED} else #{const WL_KEYBOARD_KEY_STATE_RELEASED})

-- | Hands the modifiers of another keyboard (a virtual one) to the client with the focus.
seatForwardModifiers :: (MonadIO m) => Ptr Seat -> Ptr () -> m ()
seatForwardModifiers seat keyboard = liftIO $ do
  c_seatSetKeyboard seat keyboard
  c_seatKeyboardNotifyModifiers seat (keyboard `plusPtr` #{offset struct wlr_keyboard, modifiers})

-- | Tells the client with the focus that no modifier is held, though the keyboard has some down:
-- 'seatShowModifiers' puts them back. A click which the compositor makes while a key binding is
-- held would be a click with that key to the page otherwise.
seatHideModifiers :: (MonadIO m) => Ptr Seat -> m ()
seatHideModifiers seat = liftIO $
  allocaBytes #{size struct wlr_keyboard_modifiers} $ \none -> do
    fillBytes none 0 #{size struct wlr_keyboard_modifiers}
    c_seatKeyboardNotifyModifiers seat none

-- | Tells the client with the focus which modifiers the keyboard holds now.
seatShowModifiers :: (MonadIO m) => Ptr Seat -> Ptr Keyboard -> m ()
seatShowModifiers seat keyboard = liftIO $
  c_seatKeyboardNotifyModifiers seat (castPtr keyboard `plusPtr` #{offset struct wlr_keyboard, modifiers})

-- The cursor which a client asks for ----------------------------------------------

-- | @struct wlr_seat_pointer_request_set_cursor_event@, the request of a client to
-- show a surface as the cursor while the pointer is over its windows.
data CursorRequest

-- | Emitted with a 'CursorRequest' when a client asks for a cursor. Check
-- 'cursorRequestAllowed' before obeying.
seatRequestSetCursor :: (MonadIO m) => Ptr Seat -> m (Ptr (Signal CursorRequest))
seatRequestSetCursor seat = pure (seat `plusPtr` #{offset struct wlr_seat, events.request_set_cursor})

-- | The surface to show as the cursor, or Nothing to hide the cursor.
cursorRequestSurface :: (MonadIO m) => Ptr CursorRequest -> m (Maybe (Ptr Surface))
cursorRequestSurface request = liftIO $ do
  surface <- peekByteOff request #{offset struct wlr_seat_pointer_request_set_cursor_event, surface}
  pure (if surface == nullPtr then Nothing else Just surface)

-- | The point of the cursor surface which is at the position of the pointer, in
-- the coordinates of that surface.
cursorRequestHotspot :: (MonadIO m) => Ptr CursorRequest -> m (Int, Int)
cursorRequestHotspot request = liftIO $ do
  x <- peekByteOff request #{offset struct wlr_seat_pointer_request_set_cursor_event, hotspot_x} :: IO Int32
  y <- peekByteOff request #{offset struct wlr_seat_pointer_request_set_cursor_event, hotspot_y} :: IO Int32
  pure (fromIntegral x, fromIntegral y)

-- | Whether the request comes from the client which has the pointer. A request of
-- another client has to be ignored.
cursorRequestAllowed :: (MonadIO m) => Ptr Seat -> Ptr CursorRequest -> m Bool
cursorRequestAllowed seat request = liftIO $ do
  client <- peekByteOff request #{offset struct wlr_seat_pointer_request_set_cursor_event, seat_client} :: IO (Ptr ())
  focused <- peekByteOff seat #{offset struct wlr_seat, pointer_state.focused_client} :: IO (Ptr ())
  pure (client == focused)

-- The selection ---------------------------------------------------------------------

-- | @struct wlr_seat_request_set_selection_event@, the request of a client to make
-- what it offers the selection of the seat, which is what a copy is.
data SelectionRequest

-- | Emitted with a 'SelectionRequest' when a client copies. Nothing is copied until the
-- compositor obeys it with 'selectionObey'.
seatRequestSetSelection :: (MonadIO m) => Ptr Seat -> m (Ptr (Signal SelectionRequest))
seatRequestSetSelection seat = pure (seat `plusPtr` #{offset struct wlr_seat, events.request_set_selection})

-- Safe: replacing the selection destroys the source of the one before it, which may be a
-- source of ours, whose destroy is Haskell, and emits the signal of the selection.
foreign import capi safe "wlr/types/wlr_seat.h wlr_seat_set_selection"
  c_seatSetSelection :: Ptr Seat -> Ptr () -> Word32 -> IO ()

-- | Makes what the client offered the selection of the seat. The client which has the
-- keyboard focus is told of it, and so is each client which gets the focus later, which
-- is how a paste reaches another client. A request without a source clears the selection.
selectionObey :: (MonadIO m) => Ptr Seat -> Ptr SelectionRequest -> m ()
selectionObey seat request = liftIO $ do
  source <- peekByteOff request #{offset struct wlr_seat_request_set_selection_event, source}
  serial <- peekByteOff request #{offset struct wlr_seat_request_set_selection_event, serial}
  c_seatSetSelection seat source serial

-- Safe: the source of a client sends an event to it, and the source of ours (Haskell) writes.
foreign import capi safe "wlr/types/wlr_data_device.h wlr_data_source_send"
  c_dataSourceSend :: Ptr () -> CString -> Int32 -> IO ()

foreign import capi unsafe "unistd.h pipe"
  c_pipe :: Ptr CInt -> IO CInt

foreign import capi unsafe "fcntl.h fcntl"
  c_fcntl :: CInt -> CInt -> CInt -> IO CInt

foreign import capi unsafe "unistd.h read"
  c_read :: CInt -> Ptr Word8 -> CSize -> IO CLong

foreign import capi unsafe "unistd.h write"
  c_write :: CInt -> Ptr Word8 -> CSize -> IO CLong

foreign import capi unsafe "unistd.h close"
  c_close :: CInt -> IO CInt

-- Safe: it waits, for as long as the timeout.
foreign import capi safe "poll.h poll"
  c_pollWaiting :: Ptr () -> CULong -> CInt -> IO CInt

-- | The mime type which carries the text of a source, the best of those it offers, or Nothing.
textMimeOf :: Ptr () -> IO (Maybe CString)
textMimeOf source = do
  size <- peekByteOff source (#{offset struct wlr_data_source, mime_types} + #{offset struct wl_array, size}) :: IO CSize
  array <- peekByteOff source (#{offset struct wlr_data_source, mime_types} + #{offset struct wl_array, data}) :: IO (Ptr CString)
  mimes <- if array == nullPtr then pure [] else peekArray (fromIntegral size `div` #{size char *}) array
  ranked <- mapM (\mime -> (\text -> (rank text, mime)) <$> peekCString mime) mimes
  -- The first of the best rank, as the loop which looks for a lower rank than any before it does
  pure $ case [pair | pair@(r, _) <- ranked, r < 99] of
    [] -> Nothing
    found -> Just (snd (foldl1 (\best next -> if fst next < fst best then next else best) found))
  where
    rank :: String -> Int
    rank "text/plain;charset=utf-8" = 0
    rank "UTF8_STRING" = 1
    rank "text/plain" = 2
    rank _ = 99

-- | Asks the client which copies for the text it offers, and gives the file descriptor it
-- is written to, or Nothing when the copy has no text (or clears the selection). The
-- descriptor does not block: read it with 'selectionReadChunk' while the frames go by,
-- since the client writes only once the compositor has flushed to it, and close it with
-- 'selectionClose'.
selectionReadText :: (MonadIO m) => Ptr SelectionRequest -> m (Maybe CInt)
selectionReadText request = liftIO $ do
  source <- peekByteOff request #{offset struct wlr_seat_request_set_selection_event, source} :: IO (Ptr ())
  if source == nullPtr
    then pure Nothing
    else textMimeOf source >>= maybe (pure Nothing) (readFrom source)
  where
    readFrom source mime = allocaArray 2 $ \fds -> do
      made <- c_pipe fds
      if made /= 0
        then pure Nothing
        else do
          [readEnd, writeEnd] <- peekArray 2 fds
          _ <- c_fcntl readEnd #{const F_SETFD} #{const FD_CLOEXEC}
          _ <- c_fcntl writeEnd #{const F_SETFD} #{const FD_CLOEXEC}
          flags <- c_fcntl readEnd #{const F_GETFL} 0
          _ <- c_fcntl readEnd #{const F_SETFL} (flags .|. #{const O_NONBLOCK})
          -- The write end is closed by the source once it has been handed over
          c_dataSourceSend source mime (fromIntegral writeEnd)
          pure (Just readEnd)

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

-- | The bytes which were read, if any; the descriptor does not block.
selectionReadChunk :: (MonadIO m) => CInt -> Ptr Word8 -> Int -> m ReadResult
selectionReadChunk fd buffer size = liftIO $ do
  n <- c_read fd buffer (fromIntegral size)
  if n >= 0
    then pure (if n == 0 then ReadDone else ReadSome (fromIntegral n))
    else do
      failure <- getErrno
      pure (if failure == eAGAIN || failure == eINTR then ReadWaiting else ReadFailed)

selectionClose :: (MonadIO m) => CInt -> m ()
selectionClose fd = liftIO (void (c_close fd))

-- | The memory of a source of text: the @struct wlr_data_source@ at the start, then the text and
-- its length.
textSourceText, textSourceLength, textSourceSize :: Int
textSourceText = (#{size struct wlr_data_source} + 15) `div` 16 * 16
textSourceLength = textSourceText + 8
textSourceSize = textSourceLength + 8

-- | The mime types which a text is offered as.
offeredMimes :: [String]
offeredMimes = ["text/plain;charset=utf-8", "text/plain", "UTF8_STRING", "TEXT", "STRING"]

-- | @send@ of a source of text: writes the text into the file descriptor, which is closed after.
{-# NOINLINE textSourceSend #-}
textSourceSend :: FunPtr (Ptr () -> CString -> Int32 -> IO ())
textSourceSend = unsafePerformIO $ wrapSend $ \source mime fd -> guarded "text source send" () $ do
  name <- peekCString mime
  when (name `elem` offeredMimes) $ do
    text <- peekByteOff source textSourceText :: IO (Ptr Word8)
    len <- peekByteOff source textSourceLength :: IO CSize
    -- A reader which does not read for a second is given up on, so that it cannot stop the game
    flags <- c_fcntl (fromIntegral fd) #{const F_GETFL} 0
    _ <- c_fcntl (fromIntegral fd) #{const F_SETFL} (flags .|. #{const O_NONBLOCK})
    writeAll (fromIntegral fd) text 0 (fromIntegral len)
  void (c_close (fromIntegral fd))
  where
    writeAll :: CInt -> Ptr Word8 -> Int -> Int -> IO ()
    writeAll fd text done len = when (done < len) $ do
      n <- c_write fd (text `plusPtr` done) (fromIntegral (len - done))
      if n > 0
        then writeAll fd text (done + fromIntegral n) len
        else do
          failure <- getErrno
          if n < 0 && failure == eINTR
            then writeAll fd text done len
            else when (n < 0 && failure == eAGAIN) $ do
              ready <- allocaBytes #{size struct pollfd} $ \watched -> do
                fillBytes watched 0 #{size struct pollfd}
                pokeByteOff watched #{offset struct pollfd, fd} fd
                pokeByteOff watched #{offset struct pollfd, events} (#{const POLLOUT} :: CShort)
                c_pollWaiting watched 1 1000
              when (ready > 0) $ writeAll fd text done len

-- | @destroy@ of a source of text: the text and the memory of the source go.
{-# NOINLINE textSourceDestroy #-}
textSourceDestroy :: FunPtr (Ptr () -> IO ())
textSourceDestroy = unsafePerformIO $ wrapDestroy $ \source -> guarded "text source destroy" () $ do
  text <- peekByteOff source textSourceText :: IO (Ptr Word8)
  free text
  free source

foreign import ccall "wrapper"
  wrapSend :: (Ptr () -> CString -> Int32 -> IO ()) -> IO (FunPtr (Ptr () -> CString -> Int32 -> IO ()))

foreign import ccall "wrapper"
  wrapDestroy :: (Ptr () -> IO ()) -> IO (FunPtr (Ptr () -> IO ()))

{-# NOINLINE textSourceImpl #-}
textSourceImpl :: Ptr ()
textSourceImpl = unsafePerformIO $ do
  impl <- callocBytes #{size struct wlr_data_source_impl}
  pokeByteOff impl #{offset struct wlr_data_source_impl, send} textSourceSend
  pokeByteOff impl #{offset struct wlr_data_source_impl, destroy} textSourceDestroy
  pure impl

foreign import capi unsafe "wlr/types/wlr_data_device.h wlr_data_source_init"
  c_dataSourceInit :: Ptr () -> Ptr () -> IO ()

foreign import capi unsafe "wayland-util.h wl_array_add"
  c_arrayAdd :: Ptr () -> CSize -> IO (Ptr ())

foreign import capi unsafe "string.h strdup"
  c_strdup :: CString -> IO CString

foreign import capi unsafe "wayland-server-core.h wl_display_next_serial"
  c_displayNextSerial :: Ptr Display -> IO Word32

-- | Makes UTF-8 text the selection of the seat, as a copy of the compositor itself, so that
-- the clients can paste it. The seat owns the source from then on, and frees it when the
-- selection is replaced. Returns whether it worked.
selectionOfferText :: (MonadIO m) => Ptr Seat -> CStringLen -> m Bool
selectionOfferText seat (text, size) = liftIO $ guarded "selectionOfferText" False $ do
  source <- callocBytes textSourceSize :: IO (Ptr ())
  copy <- mallocBytes (max 1 size) :: IO (Ptr Word8)
  copyBytes copy (castPtr text) size
  pokeByteOff source textSourceText copy
  pokeByteOff source textSourceLength (fromIntegral size :: CSize)
  c_dataSourceInit source textSourceImpl
  -- wlroots frees the names with the source
  mapM_
    ( \name -> do
        slot <- c_arrayAdd (source `plusPtr` #{offset struct wlr_data_source, mime_types}) #{size char *}
        when (slot /= nullPtr) $ withCString name c_strdup >>= pokeByteOff slot 0
    )
    offeredMimes
  display <- peekByteOff seat #{offset struct wlr_seat, display}
  serial <- c_displayNextSerial display
  c_seatSetSelection seat source serial
  pure True

-- Drag and drop ----------------------------------------------------------------------

-- | @struct wlr_seat_request_start_drag_event@, the request of a client to start a drag
-- with the button which it holds down.
data DragRequest

-- | Emitted with a 'DragRequest' when a client starts a drag. Nothing is dragged until the
-- compositor obeys it with 'dragObey'.
seatRequestStartDrag :: (MonadIO m) => Ptr Seat -> m (Ptr (Signal DragRequest))
seatRequestStartDrag seat = pure (seat `plusPtr` #{offset struct wlr_seat, events.request_start_drag})

foreign import capi safe "wlr/types/wlr_seat.h wlr_seat_validate_pointer_grab_serial"
  c_validatePointerGrabSerial :: Ptr Seat -> Ptr Surface -> Word32 -> IO CBool

-- Safe: a drag takes the grab of the pointer from whatever had it.
foreign import capi safe "wlr/types/wlr_seat.h wlr_seat_start_pointer_drag"
  c_startPointerDrag :: Ptr Seat -> Ptr () -> Word32 -> IO ()

-- Safe: it destroys the source, which tells its client that the drag was cancelled.
foreign import capi safe "wlr/types/wlr_data_device.h wlr_data_source_destroy"
  c_dataSourceDestroy :: Ptr () -> IO ()

-- | Starts the drag, and tells whether it started. It does only if the client asks with the
-- serial of a press of a button which it was sent; any other request is refused, and the
-- source of the drag is told that it was cancelled. From then on the pointer carries the
-- drag: the windows it enters are offered what is dragged, and letting go of the button drops it.
dragObey :: (MonadIO m) => Ptr Seat -> Ptr DragRequest -> m Bool
dragObey seat request = liftIO $ do
  drag <- peekByteOff request #{offset struct wlr_seat_request_start_drag_event, drag} :: IO (Ptr ())
  origin <- peekByteOff request #{offset struct wlr_seat_request_start_drag_event, origin}
  serial <- peekByteOff request #{offset struct wlr_seat_request_start_drag_event, serial}
  valid <- c_validatePointerGrabSerial seat origin serial
  if valid /= 0
    then c_startPointerDrag seat drag serial >> pure True
    else do
      source <- peekByteOff drag #{offset struct wlr_drag, source} :: IO (Ptr ())
      when (source /= nullPtr) $ c_dataSourceDestroy source
      pure False

-- | Whether a drag is going on, which the pointer carries.
seatDragging :: (MonadIO m) => Ptr Seat -> m Bool
seatDragging seat = liftIO $ do
  drag <- peekByteOff seat #{offset struct wlr_seat, drag} :: IO (Ptr ())
  pure (drag /= nullPtr)

-- | The surface of the icon which the client of the drag gave it to be drawn at the pointer, if it
-- gave one.
dragRequestIcon :: (MonadIO m) => Ptr DragRequest -> m (Maybe (Ptr Surface))
dragRequestIcon request = liftIO $ do
  drag <- peekByteOff request #{offset struct wlr_seat_request_start_drag_event, drag} :: IO (Ptr ())
  icon <- peekByteOff drag #{offset struct wlr_drag, icon} :: IO (Ptr ())
  if icon == nullPtr
    then pure Nothing
    else do
      surface <- peekByteOff icon #{offset struct wlr_drag_icon, surface}
      pure (if surface == nullPtr then Nothing else Just surface)
