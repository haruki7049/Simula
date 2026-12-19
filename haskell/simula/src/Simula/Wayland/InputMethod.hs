-- | Ties the clients with a text field to the input method (fcitx5, for one), as the compositor has
-- to: wlroots parses @text-input-unstable-v3@ and @input-method-unstable-v2@, and says what each
-- side asks for, but it does not carry the one to the other.
--
-- A client tells with a text input that the cursor is in a text field, and the compositor tells the
-- input method, which grabs the keys, and answers with the text to put in the field and the text
-- which it is composing. The keys which it does not use come back through a virtual keyboard
-- (@virtual-keyboard-unstable-v1@), which is handed to the client with the keyboard focus.
module Simula.Wayland.InputMethod
  ( Relay,
    Spot,
    startRelay,
    stopRelay,
    relayFocus,
    relaySpot,
    relayInputMethodPresent,
  )
where

import Control.Monad (forM_, unless, when)
import Data.Maybe (isJust)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Godot.Core (GodotM)
import UnliftIO.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Wlroots.Compositor (Surface)
import Wlroots.InputMethod
  ( InputMethod,
    InputMethodState (InputMethodState),
    InputPopup,
    KeyEvent (KeyEvent),
    KeyboardGrab,
    TextInput,
    VirtualKeyboard,
    inputMethodCommit,
    inputMethodDestroy,
    inputMethodGrabKeyboard,
    inputMethodManagerCreate,
    inputMethodManagerNewInputMethod,
    inputMethodNewPopupSurface,
    inputMethodSendActivate,
    inputMethodSendContentType,
    inputMethodSendDeactivate,
    inputMethodSendDone,
    inputMethodSendSurroundingText,
    inputMethodSendTextChangeCause,
    inputMethodSendUnavailable,
    inputMethodState,
    inputPopupDestroy,
    inputPopupSendTextInputRectangle,
    keyEvent,
    keyboardGrabDestroy,
    textInputCommit,
    textInputContentType,
    textInputCursorRectangle,
    textInputDestroy,
    textInputDisable,
    textInputEnable,
    textInputEnabled,
    textInputFocusedSurface,
    textInputManagerCreate,
    textInputManagerNewTextInput,
    textInputOwnsSurface,
    textInputSendCommitString,
    textInputSendDeleteSurroundingText,
    textInputSendDone,
    textInputSendEnter,
    textInputSendLeave,
    textInputSendPreeditString,
    textInputSurroundingText,
    textInputTextChangeCause,
    virtualKeyboardDestroy,
    virtualKeyboardKey,
    virtualKeyboardKeyboard,
    virtualKeyboardManagerCreate,
    virtualKeyboardManagerNewVirtualKeyboard,
    virtualKeyboardModifiers,
  )
import Wlroots.Seat (Keyboard, Seat, keyboardSetGrab, seatForwardKey, seatForwardModifiers)
import Wlroots.Wayland (Display, Listener, Signal, listen, unlisten)

-- | Where the cursor of the text field is, in the units of its surface: x, y, width and height.
type Spot = (Int, Int, Int, Int)

data Relay = Relay
  { logLine :: String -> GodotM (),
    -- | Called with a popup of the input method, which is shown near the cursor (see 'relaySpot')
    popupMade :: Ptr InputPopup -> GodotM (),
    seat :: Ptr Seat,
    keyboard :: Ptr Keyboard,
    -- | Where the cursor of the text field which is served is, for the popups to sit by
    spot :: IORef Spot,
    inputs :: IORef [(Ptr TextInput, [Listener])],
    method :: IORef (Maybe (Ptr InputMethod, [Listener])),
    -- | The text input which the input method serves
    active :: IORef (Maybe (Ptr TextInput)),
    -- | The surface with the keyboard focus
    focus :: IORef (Maybe (Ptr Surface)),
    popups :: IORef [Ptr InputPopup],
    machinery :: IORef [Listener]
  }

-- | Makes the globals of the three protocols, and starts to hear of what is made of them. The first
-- function says what happens, for the log; the second is given every popup of the input method.
startRelay :: Ptr Display -> Ptr Seat -> Ptr Keyboard -> (String -> GodotM ()) -> (Ptr InputPopup -> GodotM ()) -> GodotM Relay
startRelay display seatPtr keyboardPtr say madePopup = do
  relay <-
    Relay say madePopup seatPtr keyboardPtr
      <$> newIORef (0, 0, 0, 0)
      <*> newIORef []
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef Nothing
      <*> newIORef []
      <*> newIORef []
  textManager <- textInputManagerCreate display
  methodManager <- inputMethodManagerCreate display
  virtualManager <- virtualKeyboardManagerCreate display
  textHeard <- textInputManagerNewTextInput textManager >>= \signal -> listen signal (newTextInput relay)
  methodHeard <- inputMethodManagerNewInputMethod methodManager >>= \signal -> listen signal (newInputMethod relay)
  virtualHeard <- virtualKeyboardManagerNewVirtualKeyboard virtualManager >>= \signal -> listen signal (newVirtualKeyboard relay)
  writeIORef (machinery relay) [textHeard, methodHeard, virtualHeard]
  pure relay

-- | Stops hearing, before the display is destroyed.
stopRelay :: Relay -> GodotM ()
stopRelay relay = do
  readIORef (machinery relay) >>= mapM_ unlisten
  writeIORef (machinery relay) []
  readIORef (inputs relay) >>= mapM_ (mapM_ unlisten . snd)
  writeIORef (inputs relay) []
  readIORef (method relay) >>= mapM_ (mapM_ unlisten . snd)
  writeIORef (method relay) Nothing
  keyboardSetGrab (keyboard relay) nullPtr

-- | Where the cursor of the text field is: the popups of the input method sit just below it.
relaySpot :: Relay -> IORef Spot
relaySpot = spot

-- | Whether an input method has come (so that text fields are served).
relayInputMethodPresent :: Relay -> GodotM Bool
relayInputMethodPresent relay = isJust <$> readIORef (method relay)

-- Text inputs -------------------------------------------------------------------------

newTextInput :: Relay -> Ptr TextInput -> GodotM ()
newTextInput relay input = do
  enabled <- textInputEnable input >>= \signal -> listen signal (\_ -> enableInput relay input)
  committed <- textInputCommit input >>= \signal -> listen signal (\_ -> commitInput relay input)
  disabled <- textInputDisable input >>= \signal -> listen signal (\_ -> disableInput relay input)
  gone <- textInputDestroy input >>= \signal -> listen signal (\_ -> destroyInput relay input)
  modifyRef (inputs relay) ((input, [enabled, committed, disabled, gone]) :)
  -- A client which makes its text input while its window has the focus is told so at once
  readIORef (focus relay) >>= mapM_ (enterIfOwner input)
  where
    enterIfOwner field surface = do
      owns <- textInputOwnsSurface field surface
      when owns $ textInputSendEnter field surface

-- | The cursor of the client is in a text field: the input method is to serve it.
enableInput :: Relay -> Ptr TextInput -> GodotM ()
enableInput relay input = do
  focused <- textInputFocusedSurface input
  -- A text field of a window which has not the focus is none of the input method's business
  when (isJust focused) $ do
    writeIORef (active relay) (Just input)
    readIORef (method relay) >>= mapM_ (\(im, _) -> activate relay im input)

commitInput :: Relay -> Ptr TextInput -> GodotM ()
commitInput relay input = do
  current <- readIORef (active relay)
  enabled <- textInputEnabled input
  when (current == Just input && enabled) $
    readIORef (method relay) >>= mapM_ (\(im, _) -> pushState relay im input)

disableInput :: Relay -> Ptr TextInput -> GodotM ()
disableInput relay input = do
  current <- readIORef (active relay)
  when (current == Just input) $ do
    writeIORef (active relay) Nothing
    readIORef (method relay) >>= mapM_ (\(im, _) -> inputMethodSendDeactivate im >> inputMethodSendDone im)

destroyInput :: Relay -> Ptr TextInput -> GodotM ()
destroyInput relay input = do
  disableInput relay input
  gone <- atomicModifyIORef' (inputs relay) (\all' -> (filter ((/= input) . fst) all', filter ((== input) . fst) all'))
  forM_ gone (mapM_ unlisten . snd)

-- | Tells the input method that a text field is to be served, and what is known of it.
activate :: Relay -> Ptr InputMethod -> Ptr TextInput -> GodotM ()
activate relay im input = do
  logLine relay "[INPUT METHOD] A text field is served"
  inputMethodSendActivate im
  pushState relay im input

-- | Tells the input method what is known of the field, and where the cursor is.
pushState :: Relay -> Ptr InputMethod -> Ptr TextInput -> GodotM ()
pushState relay im input = do
  (text, cursor, anchor) <- textInputSurroundingText input
  cause <- textInputTextChangeCause input
  (hint, purpose) <- textInputContentType input
  rectangle <- textInputCursorRectangle input
  writeIORef (spot relay) rectangle
  inputMethodSendSurroundingText im text cursor anchor
  inputMethodSendTextChangeCause im cause
  inputMethodSendContentType im hint purpose
  inputMethodSendDone im
  -- The popups say where the cursor is from their own origin, which is just under it
  let (_, _, width, height) = rectangle
  readIORef (popups relay) >>= mapM_ (\popup -> inputPopupSendTextInputRectangle popup (0, negate height, width, height))

-- Input methods -------------------------------------------------------------------------

newInputMethod :: Relay -> Ptr InputMethod -> GodotM ()
newInputMethod relay im = do
  existing <- readIORef (method relay)
  if isJust existing
    then do
      logLine relay "[INPUT METHOD] Another input method asked to serve the seat: it is told that there is one already"
      inputMethodSendUnavailable im
    else do
      committed <- inputMethodCommit im >>= \signal -> listen signal (\_ -> inputMethodCommitted relay im)
      popup <- inputMethodNewPopupSurface im >>= \signal -> listen signal (newPopup relay)
      grabbed <- inputMethodGrabKeyboard im >>= \signal -> listen signal (newGrab relay)
      gone <- inputMethodDestroy im >>= \signal -> listen signal (\_ -> destroyInputMethod relay im)
      writeIORef (method relay) (Just (im, [committed, popup, grabbed, gone]))
      logLine relay "[INPUT METHOD] An input method serves the seat"
      -- A text field which has been enabled for a while is served from the start
      readIORef (active relay) >>= mapM_ (activate relay im)

-- | The input method wants the text put in the field.
inputMethodCommitted :: Relay -> Ptr InputMethod -> GodotM ()
inputMethodCommitted relay im = do
  current <- readIORef (active relay)
  forM_ current $ \input -> do
    InputMethodState committed composed (before, after) <- inputMethodState im
    when (before /= 0 || after /= 0) $ textInputSendDeleteSurroundingText input before after
    forM_ committed (textInputSendCommitString input)
    forM_ composed $ \(text, begin, end) -> textInputSendPreeditString input text begin end
    textInputSendDone input

destroyInputMethod :: Relay -> Ptr InputMethod -> GodotM ()
destroyInputMethod relay im = do
  found <- readIORef (method relay)
  forM_ found $ \(current, listeners) -> when (current == im) $ do
    mapM_ unlisten listeners
    writeIORef (method relay) Nothing
    keyboardSetGrab (keyboard relay) nullPtr
    logLine relay "[INPUT METHOD] The input method is gone"

-- | The input method asks for the keys: from now on they go to it, until it lets go.
newGrab :: Relay -> Ptr KeyboardGrab -> GodotM ()
newGrab relay grab = do
  keyboardSetGrab (keyboard relay) (castPtr grab)
  keyboardGrabDestroy grab >>= \signal -> listenOnce signal (\_ -> keyboardSetGrab (keyboard relay) nullPtr)

newPopup :: Relay -> Ptr InputPopup -> GodotM ()
newPopup relay popup = do
  modifyRef (popups relay) (popup :)
  inputPopupDestroy popup >>= \signal -> listenOnce signal (\_ -> modifyRef (popups relay) (filter (/= popup)))
  -- Where the cursor is, if a text field is served already
  readIORef (active relay)
    >>= mapM_
      ( \input -> do
          (_, _, width, height) <- textInputCursorRectangle input
          inputPopupSendTextInputRectangle popup (0, negate height, width, height)
      )
  popupMade relay popup

-- Virtual keyboards -----------------------------------------------------------------------

-- | A keyboard which a client makes (the input method does, to give back the keys which it does not use):
-- its keys go to the client with the focus, as those of the keyboard of the seat do.
newVirtualKeyboard :: Relay -> Ptr VirtualKeyboard -> GodotM ()
newVirtualKeyboard relay virtual = do
  let device = virtualKeyboardKeyboard virtual
  keyed <-
    virtualKeyboardKey virtual >>= \signal ->
      listen signal $ \event -> do
        KeyEvent time code pressed <- keyEvent event
        seatForwardKey (seat relay) device time code pressed
  modified <-
    virtualKeyboardModifiers virtual >>= \signal ->
      listen signal $ \_ -> seatForwardModifiers (seat relay) device
  -- The listeners go with the keyboard
  gone <- newIORef []
  destroyed <-
    virtualKeyboardDestroy virtual >>= \signal ->
      listen signal $ \_ -> readIORef gone >>= mapM_ unlisten
  writeIORef gone [keyed, modified, destroyed]

-- Focus --------------------------------------------------------------------------------------

-- | The keyboard focus is on the surface, or on none: the text inputs of its client are told that it
-- has it, and those of the one which had it that it has not.
relayFocus :: Relay -> Maybe (Ptr Surface) -> GodotM ()
relayFocus relay new = do
  fields <- map fst <$> readIORef (inputs relay)
  forM_ fields $ \input -> do
    old <- textInputFocusedSurface input
    owns <- maybe (pure False) (textInputOwnsSurface input) new
    case (old, new) of
      -- Still in the same window
      (Just before, Just now) | before == now -> pure ()
      _ -> do
        forM_ old $ \_ -> do
          disableInput relay input
          textInputSendLeave input
        when owns $ forM_ new (textInputSendEnter input)
  writeIORef (focus relay) new
  unless (isJust new) $ writeIORef (active relay) Nothing

-- | Hears a signal which ends the thing it is on, once, and stops listening: wlroots wants the signal
-- to have no listeners left when the thing is freed.
listenOnce :: Ptr (Signal a) -> (Ptr a -> GodotM ()) -> GodotM ()
listenOnce signal action = do
  self <- newIORef Nothing
  heard <- listen signal $ \payload -> do
    readIORef self >>= mapM_ unlisten
    action payload
  writeIORef self (Just heard)

modifyRef :: IORef a -> (a -> a) -> GodotM ()
modifyRef ref f = atomicModifyIORef' ref (\x -> (f x, ()))
