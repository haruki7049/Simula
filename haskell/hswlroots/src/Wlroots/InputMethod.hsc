{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | The protocols which tie a client with a text field to an input method (fcitx5, for one):
-- @text-input-unstable-v3@, which the client speaks, @input-method-unstable-v2@, which the input
-- method speaks, and @virtual-keyboard-unstable-v1@, through which the input method hands back
-- the keys which it does not use. The compositor stands between the first two, and wlroots does
-- not do that part: it only parses the protocols, and says what the clients ask for.
module Wlroots.InputMethod
  ( -- * Text inputs (the clients)
    TextInputManager,
    textInputManagerCreate,
    textInputManagerNewTextInput,
    TextInput,
    textInputEnable,
    textInputCommit,
    textInputDisable,
    textInputDestroy,
    textInputEnabled,
    textInputSurroundingText,
    textInputTextChangeCause,
    textInputContentType,
    textInputCursorRectangle,
    textInputSendEnter,
    textInputSendLeave,
    textInputSendPreeditString,
    textInputSendCommitString,
    textInputSendDeleteSurroundingText,
    textInputSendDone,
    textInputFocusedSurface,
    textInputOwnsSurface,

    -- * Input methods
    InputMethodManager,
    inputMethodManagerCreate,
    inputMethodManagerNewInputMethod,
    InputMethod,
    inputMethodCommit,
    inputMethodNewPopupSurface,
    inputMethodGrabKeyboard,
    inputMethodDestroy,
    inputMethodSendActivate,
    inputMethodSendDeactivate,
    inputMethodSendSurroundingText,
    inputMethodSendContentType,
    inputMethodSendTextChangeCause,
    inputMethodSendDone,
    inputMethodSendUnavailable,
    InputMethodState (..),
    inputMethodState,

    -- * The popups of an input method (the list of candidates)
    InputPopup,
    inputPopupSurface,
    inputPopupDestroy,
    inputPopupSendTextInputRectangle,

    -- * The grab of the keyboard
    KeyboardGrab,
    keyboardGrabDestroy,
    keyboardGrabSendKey,
    keyboardGrabSendModifiers,
    keyboardGrabSetKeyboard,

    -- * Keyboards which a client makes
    VirtualKeyboardManager,
    virtualKeyboardManagerCreate,
    virtualKeyboardManagerNewVirtualKeyboard,
    VirtualKeyboard,
    virtualKeyboardKeyboard,
    virtualKeyboardKey,
    virtualKeyboardModifiers,
    virtualKeyboardDestroy,
    KeyEvent (..),
    keyEvent,
  )
where

#include <wlr/types/wlr_compositor.h>
#include <wlr/types/wlr_input_method_v2.h>
#include <wlr/types/wlr_keyboard.h>
#include <wlr/types/wlr_text_input_v3.h>
#include <wlr/types/wlr_virtual_keyboard_v1.h>

import Control.Monad.IO.Class (MonadIO (..))
import Data.Int (Int32)
import Data.Word (Word32)
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CBool (..), CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import Wlroots.Compositor (Surface)
import Wlroots.Wayland (Display, Signal)

-- Text inputs ---------------------------------------------------------------------

-- | @struct wlr_text_input_manager_v3@
data TextInputManager

-- | @struct wlr_text_input_v3@: what a client has for a text field, one per seat.
data TextInput

foreign import capi unsafe "wlr/types/wlr_text_input_v3.h wlr_text_input_manager_v3_create"
  c_textInputManagerCreate :: Ptr Display -> IO (Ptr TextInputManager)

-- | Creates the @zwp_text_input_manager_v3@ global.
textInputManagerCreate :: (MonadIO m) => Ptr Display -> m (Ptr TextInputManager)
textInputManagerCreate display = liftIO (c_textInputManagerCreate display)

-- | Emitted with a 'TextInput' when a client makes one. It is told of the surface which has the
-- keyboard focus with 'textInputSendEnter'.
textInputManagerNewTextInput :: (MonadIO m) => Ptr TextInputManager -> m (Ptr (Signal TextInput))
textInputManagerNewTextInput manager = pure (manager `plusPtr` #{offset struct wlr_text_input_manager_v3, events.new_text_input})

-- | Emitted when its client enables the text input (it has a text field with the cursor in it). The
-- client sends what it knows of the field with the same commit. The signal brings no data (it is
-- null): keep the text input which was listened to.
textInputEnable :: (MonadIO m) => Ptr TextInput -> m (Ptr (Signal ()))
textInputEnable input = pure (input `plusPtr` #{offset struct wlr_text_input_v3, events.enable})

-- | Emitted when its client commits a change of the field, while the text input is enabled. Like the
-- other signals of a text input, it brings no data to rely on.
textInputCommit :: (MonadIO m) => Ptr TextInput -> m (Ptr (Signal ()))
textInputCommit input = pure (input `plusPtr` #{offset struct wlr_text_input_v3, events.commit})

-- | Emitted when its client disables the text input: the cursor has left the field.
textInputDisable :: (MonadIO m) => Ptr TextInput -> m (Ptr (Signal ()))
textInputDisable input = pure (input `plusPtr` #{offset struct wlr_text_input_v3, events.disable})

-- | Emitted when the text input is destroyed. Remove every listener on it by then.
textInputDestroy :: (MonadIO m) => Ptr TextInput -> m (Ptr (Signal ()))
textInputDestroy input = pure (input `plusPtr` #{offset struct wlr_text_input_v3, events.destroy})

-- | Whether the client has the text input enabled, as of its last commit.
textInputEnabled :: (MonadIO m) => Ptr TextInput -> m Bool
textInputEnabled input = liftIO $ (/= 0) <$> (peekByteOff input #{offset struct wlr_text_input_v3, current_enabled} :: IO CBool)

-- | The text around the cursor, and where the cursor and the anchor of the selection are in it (in
-- bytes), as the client last committed them. Empty if it said nothing.
textInputSurroundingText :: (MonadIO m) => Ptr TextInput -> m (String, Word32, Word32)
textInputSurroundingText input = liftIO $ do
  text <- peekByteOff input #{offset struct wlr_text_input_v3, current.surrounding.text} :: IO CString
  cursor <- peekByteOff input #{offset struct wlr_text_input_v3, current.surrounding.cursor}
  anchor <- peekByteOff input #{offset struct wlr_text_input_v3, current.surrounding.anchor}
  string <- if text == nullPtr then pure "" else peekCString text
  pure (string, cursor, anchor)

-- | Why the text changed, as the client committed it (0 is the input method, 1 is anything else).
textInputTextChangeCause :: (MonadIO m) => Ptr TextInput -> m Word32
textInputTextChangeCause input = liftIO $ peekByteOff input #{offset struct wlr_text_input_v3, current.text_change_cause}

-- | The hint and the purpose of the field: what it is for, which the input method may go by.
textInputContentType :: (MonadIO m) => Ptr TextInput -> m (Word32, Word32)
textInputContentType input = liftIO $ do
  hint <- peekByteOff input #{offset struct wlr_text_input_v3, current.content_type.hint}
  purpose <- peekByteOff input #{offset struct wlr_text_input_v3, current.content_type.purpose}
  pure (hint, purpose)

-- | Where the cursor is, in coordinates of the surface: x, y, width and height.
textInputCursorRectangle :: (MonadIO m) => Ptr TextInput -> m (Int, Int, Int, Int)
textInputCursorRectangle input = liftIO $ do
  let box = input `plusPtr` #{offset struct wlr_text_input_v3, current.cursor_rectangle}
  x <- peekByteOff box #{offset struct wlr_box, x} :: IO CInt
  y <- peekByteOff box #{offset struct wlr_box, y} :: IO CInt
  width <- peekByteOff box #{offset struct wlr_box, width} :: IO CInt
  height <- peekByteOff box #{offset struct wlr_box, height} :: IO CInt
  pure (fromIntegral x, fromIntegral y, fromIntegral width, fromIntegral height)

-- Safe: the surface of the client is told, which may end up in a listener of Haskell.
foreign import capi safe "wlr/types/wlr_text_input_v3.h wlr_text_input_v3_send_enter"
  c_textInputSendEnter :: Ptr TextInput -> Ptr Surface -> IO ()

-- | Tells the client that the surface has the keyboard focus, so that the text fields in it may be
-- enabled.
textInputSendEnter :: (MonadIO m) => Ptr TextInput -> Ptr Surface -> m ()
textInputSendEnter input surface = liftIO (c_textInputSendEnter input surface)

foreign import capi safe "wlr/types/wlr_text_input_v3.h wlr_text_input_v3_send_leave"
  c_textInputSendLeave :: Ptr TextInput -> IO ()

-- | Tells the client that the surface which it was told of has lost the keyboard focus.
textInputSendLeave :: (MonadIO m) => Ptr TextInput -> m ()
textInputSendLeave input = liftIO (c_textInputSendLeave input)

foreign import capi safe "wlr/types/wlr_text_input_v3.h wlr_text_input_v3_send_preedit_string"
  c_textInputSendPreeditString :: Ptr TextInput -> CString -> Int32 -> Int32 -> IO ()

-- | Sends the text which is being composed, and where in it the cursor is (in bytes). Followed by
-- 'textInputSendDone'.
textInputSendPreeditString :: (MonadIO m) => Ptr TextInput -> String -> Int -> Int -> m ()
textInputSendPreeditString input text begin end =
  liftIO $ withCString text $ \string ->
    c_textInputSendPreeditString input string (fromIntegral begin) (fromIntegral end)

foreign import capi safe "wlr/types/wlr_text_input_v3.h wlr_text_input_v3_send_commit_string"
  c_textInputSendCommitString :: Ptr TextInput -> CString -> IO ()

-- | Sends the text which is to be put in the field. Followed by 'textInputSendDone'.
textInputSendCommitString :: (MonadIO m) => Ptr TextInput -> String -> m ()
textInputSendCommitString input text = liftIO $ withCString text (c_textInputSendCommitString input)

foreign import capi safe "wlr/types/wlr_text_input_v3.h wlr_text_input_v3_send_delete_surrounding_text"
  c_textInputSendDeleteSurroundingText :: Ptr TextInput -> Word32 -> Word32 -> IO ()

-- | Asks the client to delete that many bytes before the cursor, and after it. Followed by
-- 'textInputSendDone'.
textInputSendDeleteSurroundingText :: (MonadIO m) => Ptr TextInput -> Word32 -> Word32 -> m ()
textInputSendDeleteSurroundingText input before after = liftIO (c_textInputSendDeleteSurroundingText input before after)

foreign import capi safe "wlr/types/wlr_text_input_v3.h wlr_text_input_v3_send_done"
  c_textInputSendDone :: Ptr TextInput -> IO ()

-- | Ends a group of changes, which the client applies together.
textInputSendDone :: (MonadIO m) => Ptr TextInput -> m ()
textInputSendDone input = liftIO (c_textInputSendDone input)

-- | The surface which the client was told of with 'textInputSendEnter', if it has not left it.
textInputFocusedSurface :: (MonadIO m) => Ptr TextInput -> m (Maybe (Ptr Surface))
textInputFocusedSurface input = liftIO $ do
  surface <- peekByteOff input #{offset struct wlr_text_input_v3, focused_surface} :: IO (Ptr Surface)
  pure (if surface == nullPtr then Nothing else Just surface)

foreign import capi unsafe "wayland-server-core.h wl_resource_get_client"
  c_resourceGetClient :: Ptr () -> IO (Ptr ())

-- | Whether the text input and the surface belong to the one client, which is who a text input is to
-- hear of the focus of.
textInputOwnsSurface :: (MonadIO m) => Ptr TextInput -> Ptr Surface -> m Bool
textInputOwnsSurface input surface = liftIO $ do
  inputResource <- peekByteOff input #{offset struct wlr_text_input_v3, resource} :: IO (Ptr ())
  surfaceResource <- peekByteOff surface #{offset struct wlr_surface, resource} :: IO (Ptr ())
  if inputResource == nullPtr || surfaceResource == nullPtr
    then pure False
    else (==) <$> c_resourceGetClient inputResource <*> c_resourceGetClient surfaceResource

-- Input methods -------------------------------------------------------------------

-- | @struct wlr_input_method_manager_v2@
data InputMethodManager

-- | @struct wlr_input_method_v2@: the input method of the seat. There is one at most.
data InputMethod

foreign import capi unsafe "wlr/types/wlr_input_method_v2.h wlr_input_method_manager_v2_create"
  c_inputMethodManagerCreate :: Ptr Display -> IO (Ptr InputMethodManager)

-- | Creates the @zwp_input_method_manager_v2@ global.
inputMethodManagerCreate :: (MonadIO m) => Ptr Display -> m (Ptr InputMethodManager)
inputMethodManagerCreate display = liftIO (c_inputMethodManagerCreate display)

-- | Emitted with an 'InputMethod' when a client becomes the input method of the seat. A second one
-- is to be told that it is unavailable with 'inputMethodSendUnavailable'.
inputMethodManagerNewInputMethod :: (MonadIO m) => Ptr InputMethodManager -> m (Ptr (Signal InputMethod))
inputMethodManagerNewInputMethod manager = pure (manager `plusPtr` #{offset struct wlr_input_method_manager_v2, events.new_input_method})

-- | Emitted when the input method commits what it wants done to the field: the text to put in it, the
-- text which is being composed, and the text around the cursor to delete. Read it with
-- 'inputMethodState'; the signal brings no data to rely on.
inputMethodCommit :: (MonadIO m) => Ptr InputMethod -> m (Ptr (Signal ()))
inputMethodCommit method = pure (method `plusPtr` #{offset struct wlr_input_method_v2, events.commit})

-- | Emitted with an 'InputPopup' when the input method makes a surface which is to be shown by the
-- text field: the list of candidates.
inputMethodNewPopupSurface :: (MonadIO m) => Ptr InputMethod -> m (Ptr (Signal InputPopup))
inputMethodNewPopupSurface method = pure (method `plusPtr` #{offset struct wlr_input_method_v2, events.new_popup_surface})

-- | Emitted with a 'KeyboardGrab' when the input method asks for the keys, so that they go to it
-- before they go to a client.
inputMethodGrabKeyboard :: (MonadIO m) => Ptr InputMethod -> m (Ptr (Signal KeyboardGrab))
inputMethodGrabKeyboard method = pure (method `plusPtr` #{offset struct wlr_input_method_v2, events.grab_keyboard})

-- | Emitted when the input method is destroyed. Remove every listener on it, and drop it, by then.
inputMethodDestroy :: (MonadIO m) => Ptr InputMethod -> m (Ptr (Signal ()))
inputMethodDestroy method = pure (method `plusPtr` #{offset struct wlr_input_method_v2, events.destroy})

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_v2_send_activate"
  c_inputMethodSendActivate :: Ptr InputMethod -> IO ()

-- | Tells the input method that a text field is to be served. Followed by what is known of the field,
-- and by 'inputMethodSendDone'.
inputMethodSendActivate :: (MonadIO m) => Ptr InputMethod -> m ()
inputMethodSendActivate method = liftIO (c_inputMethodSendActivate method)

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_v2_send_deactivate"
  c_inputMethodSendDeactivate :: Ptr InputMethod -> IO ()

-- | Tells the input method that there is no text field to serve any more.
inputMethodSendDeactivate :: (MonadIO m) => Ptr InputMethod -> m ()
inputMethodSendDeactivate method = liftIO (c_inputMethodSendDeactivate method)

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_v2_send_surrounding_text"
  c_inputMethodSendSurroundingText :: Ptr InputMethod -> CString -> Word32 -> Word32 -> IO ()

-- | Tells the input method the text around the cursor, and where the cursor and the anchor are in it.
inputMethodSendSurroundingText :: (MonadIO m) => Ptr InputMethod -> String -> Word32 -> Word32 -> m ()
inputMethodSendSurroundingText method text cursor anchor =
  liftIO $ withCString text $ \string -> c_inputMethodSendSurroundingText method string cursor anchor

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_v2_send_content_type"
  c_inputMethodSendContentType :: Ptr InputMethod -> Word32 -> Word32 -> IO ()

-- | Tells the input method what the field is for.
inputMethodSendContentType :: (MonadIO m) => Ptr InputMethod -> Word32 -> Word32 -> m ()
inputMethodSendContentType method hint purpose = liftIO (c_inputMethodSendContentType method hint purpose)

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_v2_send_text_change_cause"
  c_inputMethodSendTextChangeCause :: Ptr InputMethod -> Word32 -> IO ()

-- | Tells the input method why the text has changed.
inputMethodSendTextChangeCause :: (MonadIO m) => Ptr InputMethod -> Word32 -> m ()
inputMethodSendTextChangeCause method cause = liftIO (c_inputMethodSendTextChangeCause method cause)

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_v2_send_done"
  c_inputMethodSendDone :: Ptr InputMethod -> IO ()

-- | Ends a group of changes, which the input method applies together.
inputMethodSendDone :: (MonadIO m) => Ptr InputMethod -> m ()
inputMethodSendDone method = liftIO (c_inputMethodSendDone method)

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_v2_send_unavailable"
  c_inputMethodSendUnavailable :: Ptr InputMethod -> IO ()

-- | Tells a client which asked to be the input method that there is one already.
inputMethodSendUnavailable :: (MonadIO m) => Ptr InputMethod -> m ()
inputMethodSendUnavailable method = liftIO (c_inputMethodSendUnavailable method)

-- | What the input method has committed: the text to put in the field, the text which it is composing
-- with where the cursor is in it, and how much text around the cursor it wants deleted.
data InputMethodState = InputMethodState
  { commitText :: Maybe String,
    preedit :: Maybe (String, Int, Int),
    deleteSurrounding :: (Word32, Word32)
  }
  deriving (Eq, Show)

inputMethodState :: (MonadIO m) => Ptr InputMethod -> m InputMethodState
inputMethodState method = liftIO $ do
  commit <- peekByteOff method #{offset struct wlr_input_method_v2, current.commit_text} :: IO CString
  preeditText <- peekByteOff method #{offset struct wlr_input_method_v2, current.preedit.text} :: IO CString
  begin <- peekByteOff method #{offset struct wlr_input_method_v2, current.preedit.cursor_begin} :: IO Int32
  end <- peekByteOff method #{offset struct wlr_input_method_v2, current.preedit.cursor_end} :: IO Int32
  before <- peekByteOff method #{offset struct wlr_input_method_v2, current.delete.before_length}
  after <- peekByteOff method #{offset struct wlr_input_method_v2, current.delete.after_length}
  committed <- if commit == nullPtr then pure Nothing else Just <$> peekCString commit
  composed <- if preeditText == nullPtr then pure Nothing else (\text -> Just (text, fromIntegral begin, fromIntegral end)) <$> peekCString preeditText
  pure (InputMethodState committed composed (before, after))

-- Popups --------------------------------------------------------------------------

-- | @struct wlr_input_popup_surface_v2@
data InputPopup

-- | The surface which the popup is made of.
inputPopupSurface :: (MonadIO m) => Ptr InputPopup -> m (Ptr Surface)
inputPopupSurface popup = liftIO $ peekByteOff popup #{offset struct wlr_input_popup_surface_v2, surface}

-- | Emitted when the popup is destroyed. Remove every listener on it, and on its surface, by then.
inputPopupDestroy :: (MonadIO m) => Ptr InputPopup -> m (Ptr (Signal ()))
inputPopupDestroy popup = pure (popup `plusPtr` #{offset struct wlr_input_popup_surface_v2, events.destroy})

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_popup_surface_v2_send_text_input_rectangle"
  c_inputPopupSendTextInputRectangle :: Ptr InputPopup -> Ptr () -> IO ()

-- | Tells the input method where the cursor is, in the coordinates of the surface of the popup, so
-- that it may put what it shows out of the way.
inputPopupSendTextInputRectangle :: (MonadIO m) => Ptr InputPopup -> (Int, Int, Int, Int) -> m ()
inputPopupSendTextInputRectangle popup (x, y, width, height) =
  liftIO $ allocaBytes #{size struct wlr_box} $ \box -> do
    pokeByteOff box #{offset struct wlr_box, x} (fromIntegral x :: CInt)
    pokeByteOff box #{offset struct wlr_box, y} (fromIntegral y :: CInt)
    pokeByteOff box #{offset struct wlr_box, width} (fromIntegral width :: CInt)
    pokeByteOff box #{offset struct wlr_box, height} (fromIntegral height :: CInt)
    c_inputPopupSendTextInputRectangle popup box

-- The grab of the keyboard ---------------------------------------------------------

-- | @struct wlr_input_method_keyboard_grab_v2@
data KeyboardGrab

-- | Emitted when the grab ends: the input method has let go of it, or is gone. Stop sending the keys
-- to it by then.
keyboardGrabDestroy :: (MonadIO m) => Ptr KeyboardGrab -> m (Ptr (Signal KeyboardGrab))
keyboardGrabDestroy grab = pure (grab `plusPtr` #{offset struct wlr_input_method_keyboard_grab_v2, events.destroy})

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_keyboard_grab_v2_send_key"
  c_keyboardGrabSendKey :: Ptr KeyboardGrab -> Word32 -> Word32 -> Word32 -> IO ()

-- | Sends a key (the Linux code, and whether it is pressed) to the input method instead of the
-- client.
keyboardGrabSendKey :: (MonadIO m) => Ptr KeyboardGrab -> Word32 -> Word32 -> Bool -> m ()
keyboardGrabSendKey grab time code pressed =
  liftIO $ c_keyboardGrabSendKey grab time code (if pressed then #{const WL_KEYBOARD_KEY_STATE_PRESSED} else #{const WL_KEYBOARD_KEY_STATE_RELEASED})

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_keyboard_grab_v2_send_modifiers"
  c_keyboardGrabSendModifiers :: Ptr KeyboardGrab -> Ptr () -> IO ()

-- | Sends the modifiers of the keyboard (its @struct wlr_keyboard_modifiers@) to the input method.
keyboardGrabSendModifiers :: (MonadIO m) => Ptr KeyboardGrab -> Ptr () -> m ()
keyboardGrabSendModifiers grab modifiers = liftIO (c_keyboardGrabSendModifiers grab modifiers)

foreign import capi safe "wlr/types/wlr_input_method_v2.h wlr_input_method_keyboard_grab_v2_set_keyboard"
  c_keyboardGrabSetKeyboard :: Ptr KeyboardGrab -> Ptr () -> IO ()

-- | Says which keyboard the keys come from, so that the input method has its keymap.
keyboardGrabSetKeyboard :: (MonadIO m) => Ptr KeyboardGrab -> Ptr () -> m ()
keyboardGrabSetKeyboard grab keyboard = liftIO (c_keyboardGrabSetKeyboard grab keyboard)

-- Virtual keyboards -----------------------------------------------------------------

-- | @struct wlr_virtual_keyboard_manager_v1@
data VirtualKeyboardManager

-- | @struct wlr_virtual_keyboard_v1@: a keyboard which a client drives, as the input method does with
-- the keys which it does not use.
data VirtualKeyboard

foreign import capi unsafe "wlr/types/wlr_virtual_keyboard_v1.h wlr_virtual_keyboard_manager_v1_create"
  c_virtualKeyboardManagerCreate :: Ptr Display -> IO (Ptr VirtualKeyboardManager)

-- | Creates the @zwp_virtual_keyboard_manager_v1@ global.
virtualKeyboardManagerCreate :: (MonadIO m) => Ptr Display -> m (Ptr VirtualKeyboardManager)
virtualKeyboardManagerCreate display = liftIO (c_virtualKeyboardManagerCreate display)

-- | Emitted with a 'VirtualKeyboard' when a client makes one.
virtualKeyboardManagerNewVirtualKeyboard :: (MonadIO m) => Ptr VirtualKeyboardManager -> m (Ptr (Signal VirtualKeyboard))
virtualKeyboardManagerNewVirtualKeyboard manager = pure (manager `plusPtr` #{offset struct wlr_virtual_keyboard_manager_v1, events.new_virtual_keyboard})

-- | The @struct wlr_keyboard@ inside of the virtual keyboard, which the seat takes keys from.
virtualKeyboardKeyboard :: Ptr VirtualKeyboard -> Ptr ()
virtualKeyboardKeyboard keyboard = castPtr keyboard `plusPtr` #{offset struct wlr_virtual_keyboard_v1, keyboard}

-- | Emitted with a 'KeyEvent' when the client presses or releases a key of the virtual keyboard.
virtualKeyboardKey :: (MonadIO m) => Ptr VirtualKeyboard -> m (Ptr (Signal KeyEvent))
virtualKeyboardKey keyboard = pure (virtualKeyboardKeyboard keyboard `plusPtr` #{offset struct wlr_keyboard, events.key})

-- | Emitted when the modifiers of the virtual keyboard change, with the keyboard.
virtualKeyboardModifiers :: (MonadIO m) => Ptr VirtualKeyboard -> m (Ptr (Signal ()))
virtualKeyboardModifiers keyboard = pure (virtualKeyboardKeyboard keyboard `plusPtr` #{offset struct wlr_keyboard, events.modifiers})

-- | Emitted when the virtual keyboard is destroyed. Remove every listener on it by then.
virtualKeyboardDestroy :: (MonadIO m) => Ptr VirtualKeyboard -> m (Ptr (Signal ()))
virtualKeyboardDestroy keyboard = pure (virtualKeyboardKeyboard keyboard `plusPtr` #{offset struct wlr_keyboard, base.events.destroy})

-- | @struct wlr_keyboard_key_event@
data KeyEvent = KeyEvent
  { eventTime :: Word32,
    eventCode :: Word32,
    eventPressed :: Bool
  }
  deriving (Eq, Show)

-- | Reads the event which comes with a key signal.
keyEvent :: (MonadIO m) => Ptr KeyEvent -> m KeyEvent
keyEvent event = liftIO $ do
  time <- peekByteOff event #{offset struct wlr_keyboard_key_event, time_msec}
  code <- peekByteOff event #{offset struct wlr_keyboard_key_event, keycode}
  state <- peekByteOff event #{offset struct wlr_keyboard_key_event, state} :: IO Word32
  pure (KeyEvent time code (state == #{const WL_KEYBOARD_KEY_STATE_PRESSED}))
