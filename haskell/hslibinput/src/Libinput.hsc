{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | The keyboards of a seat, read with libinput. The devices are opened through
-- libseat, so that a user who is not in the group of the devices can read them when
-- logind or seatd gives them out, as a compositor does.
--
-- Everything but the log handlers (which take a @va_list@, so they stay in
-- @cbits/hslibinput.c@) is written here. libseat and libinput call back into this
-- module (the listener of the seat, and the interface which opens and closes the
-- devices), so every call of theirs which can do so is imported @safe@: an @unsafe@
-- call must not enter Haskell again.
module Libinput
  ( Libinput,
    open,
    close,

    -- * Waiting and reading
    seatFd,
    inputFd,
    dispatch,
    KeyEvent (..),
    nextKey,
  )
where

#include <errno.h>
#include <poll.h>
#include <libinput.h>
#include <libseat.h>
#include <libudev.h>

import Control.Exception (SomeException, try)
import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust)
import Data.Word (Word32)
import Foreign.C.Error (Errno (..), eBUSY, eINTR, eINVAL, eIO, eNOMEM, eTIMEDOUT, getErrno)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CShort (..), CUInt (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes, mallocBytes)
import Foreign.Ptr (FunPtr, Ptr, castPtr, nullPtr)
import Foreign.StablePtr (StablePtr, castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)
import Foreign.Storable (peek, poke, pokeByteOff)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

-- | A seat of libseat, and a libinput context on it. The pointer is a 'StablePtr' to
-- the state, which the callbacks of libseat and libinput get back as their user data.
data Libinput

-- | A key which went down or up.
data KeyEvent = KeyEvent
  { -- | The code of @linux/input-event-codes.h@
    keyCode :: Word32,
    keyPressed :: Bool,
    -- | In milliseconds
    keyTime :: Word32
  }
  deriving (Eq, Show)

-- | @struct libseat@
data Seat

-- | @struct udev@
data Udev

-- | @struct libinput@
data Input

-- | @struct libinput_event@
data Event

-- | @struct libinput_event_keyboard@
data KeyboardEvent

-- | The state which the callbacks share with the functions of this module.
data Context = Context
  { contextSeat :: IORef (Ptr Seat),
    contextUdev :: IORef (Ptr Udev),
    contextInput :: IORef (Ptr Input),
    -- | Whether libseat has said that the seat is active
    contextActive :: IORef Bool,
    -- | The devices which libseat has opened for libinput, as the file descriptor which
    -- libinput closes them by, and the id which libseat does
    contextDevices :: IORef [(CInt, CInt)]
  }

-- Foreign functions -------------------------------------------------------------
--
-- Safe when the call can reach a callback of this module, which is every call of
-- libseat which talks to the seat (its events are handled on the way) and every call of
-- libinput which opens, closes, suspends or resumes devices; unsafe for the rest.

foreign import capi safe "libseat.h libseat_open_seat"
  c_libseat_open_seat :: Ptr SeatListener -> Ptr () -> IO (Ptr Seat)

foreign import capi safe "libseat.h libseat_close_seat"
  c_libseat_close_seat :: Ptr Seat -> IO CInt

foreign import capi safe "libseat.h libseat_dispatch"
  c_libseat_dispatch :: Ptr Seat -> CInt -> IO CInt

foreign import capi safe "libseat.h libseat_open_device"
  c_libseat_open_device :: Ptr Seat -> CString -> Ptr CInt -> IO CInt

foreign import capi safe "libseat.h libseat_close_device"
  c_libseat_close_device :: Ptr Seat -> CInt -> IO CInt

foreign import capi safe "libseat.h libseat_disable_seat"
  c_libseat_disable_seat :: Ptr Seat -> IO CInt

foreign import capi unsafe "libseat.h libseat_get_fd"
  c_libseat_get_fd :: Ptr Seat -> IO CInt

foreign import capi unsafe "libseat.h libseat_seat_name"
  c_libseat_seat_name :: Ptr Seat -> IO CString

foreign import capi unsafe "libseat.h libseat_set_log_handler"
  c_libseat_set_log_handler :: FunPtr () -> IO ()

foreign import capi unsafe "libseat.h libseat_set_log_level"
  c_libseat_set_log_level :: CInt -> IO ()

foreign import capi unsafe "libudev.h udev_new"
  c_udev_new :: IO (Ptr Udev)

foreign import capi unsafe "libudev.h udev_unref"
  c_udev_unref :: Ptr Udev -> IO (Ptr Udev)

foreign import capi unsafe "libinput.h libinput_udev_create_context"
  c_libinput_udev_create_context :: Ptr InputInterface -> Ptr () -> Ptr Udev -> IO (Ptr Input)

-- Opens the devices of the seat, which calls open_restricted
foreign import capi safe "libinput.h libinput_udev_assign_seat"
  c_libinput_udev_assign_seat :: Ptr Input -> CString -> IO CInt

foreign import capi safe "libinput.h libinput_resume"
  c_libinput_resume :: Ptr Input -> IO CInt

foreign import capi safe "libinput.h libinput_suspend"
  c_libinput_suspend :: Ptr Input -> IO ()

-- Closes the devices, which calls close_restricted
foreign import capi safe "libinput.h libinput_unref"
  c_libinput_unref :: Ptr Input -> IO (Ptr Input)

foreign import capi safe "libinput.h libinput_dispatch"
  c_libinput_dispatch :: Ptr Input -> IO CInt

foreign import capi unsafe "libinput.h libinput_get_fd"
  c_libinput_get_fd :: Ptr Input -> IO CInt

foreign import capi unsafe "libinput.h libinput_get_event"
  c_libinput_get_event :: Ptr Input -> IO (Ptr Event)

foreign import capi unsafe "libinput.h libinput_event_destroy"
  c_libinput_event_destroy :: Ptr Event -> IO ()

foreign import capi unsafe "libinput.h libinput_event_get_type"
  c_libinput_event_get_type :: Ptr Event -> IO CInt

foreign import capi unsafe "libinput.h libinput_event_get_keyboard_event"
  c_libinput_event_get_keyboard_event :: Ptr Event -> IO (Ptr KeyboardEvent)

foreign import capi unsafe "libinput.h libinput_event_keyboard_get_key"
  c_libinput_event_keyboard_get_key :: Ptr KeyboardEvent -> IO Word32

foreign import capi unsafe "libinput.h libinput_event_keyboard_get_key_state"
  c_libinput_event_keyboard_get_key_state :: Ptr KeyboardEvent -> IO CInt

foreign import capi unsafe "libinput.h libinput_event_keyboard_get_time"
  c_libinput_event_keyboard_get_time :: Ptr KeyboardEvent -> IO Word32

foreign import capi unsafe "libinput.h libinput_log_set_handler"
  c_libinput_log_set_handler :: Ptr Input -> FunPtr () -> IO ()

foreign import capi unsafe "libinput.h libinput_log_set_priority"
  c_libinput_log_set_priority :: Ptr Input -> CInt -> IO ()

foreign import capi safe "poll.h poll"
  c_poll :: Ptr PollFd -> CUInt -> CInt -> IO CInt

-- | @struct pollfd@
data PollFd

-- | The log handlers, which are in C: they take a @va_list@.
foreign import ccall unsafe "&hslibinput_log_seat"
  logSeat :: FunPtr ()

foreign import ccall unsafe "&hslibinput_log_input"
  logInput :: FunPtr ()

-- | The two tables of callbacks which libseat and libinput are given.
data SeatListener

data InputInterface

type SeatCallback = Ptr Seat -> Ptr () -> IO ()

type OpenRestricted = CString -> CInt -> Ptr () -> IO CInt

type CloseRestricted = CInt -> Ptr () -> IO ()

foreign import ccall "wrapper"
  wrapSeatCallback :: SeatCallback -> IO (FunPtr SeatCallback)

foreign import ccall "wrapper"
  wrapOpenRestricted :: OpenRestricted -> IO (FunPtr OpenRestricted)

foreign import ccall "wrapper"
  wrapCloseRestricted :: CloseRestricted -> IO (FunPtr CloseRestricted)

-- Callbacks ---------------------------------------------------------------------

-- | Runs a callback, and gives the default if it throws: an exception cannot be left to
-- cross into C.
guarded :: a -> String -> IO a -> IO a
guarded fallback name action =
  try action >>= \result -> case result of
    Right value -> pure value
    Left exception -> do
      hPutStrLn stderr ("[hslibinput] " ++ name ++ " failed: " ++ show (exception :: SomeException))
      pure fallback

contextOf :: Ptr () -> IO Context
contextOf = deRefStablePtr . castPtrToStablePtr

enableSeat :: SeatCallback
enableSeat _ userData = guarded () "enable_seat" $ do
  context <- contextOf userData
  writeIORef (contextActive context) True
  input <- readIORef (contextInput context)
  when (input /= nullPtr) $ () <$ c_libinput_resume input

disableSeat :: SeatCallback
disableSeat seat userData = guarded () "disable_seat" $ do
  context <- contextOf userData
  writeIORef (contextActive context) False
  input <- readIORef (contextInput context)
  when (input /= nullPtr) $ c_libinput_suspend input
  () <$ c_libseat_disable_seat seat

-- | Asks libseat for the device, which is given to libinput as a file descriptor.
-- Returns the descriptor, or the negative of the error, as libinput wants.
openRestricted :: OpenRestricted
-- libseat decides how the device is opened, so the flags are not used
openRestricted path _flags userData = guarded (negate eIOCode) "open_restricted" $ do
  context <- contextOf userData
  active <- readIORef (contextActive context)
  if not active
    then pure (negate (errnoCode eBUSY))
    else do
      seat <- readIORef (contextSeat context)
      alloca $ \fdPointer -> do
        poke fdPointer (-1)
        identifier <- c_libseat_open_device seat path fdPointer
        if identifier < 0
          then negate . errnoCode <$> getErrno
          else do
            fd <- peek fdPointer
            atomicModifyIORef' (contextDevices context) (\devices -> ((fd, identifier) : devices, ()))
            pure fd

closeRestricted :: CloseRestricted
closeRestricted fd userData = guarded () "close_restricted" $ do
  context <- contextOf userData
  found <- atomicModifyIORef' (contextDevices context) $ \devices ->
    case break ((== fd) . fst) devices of
      (before, (_, identifier) : after) -> (before ++ after, Just identifier)
      _ -> (devices, Nothing)
  seat <- readIORef (contextSeat context)
  mapM_ (\identifier -> c_libseat_close_device seat identifier) found

-- | The tables of callbacks. libseat and libinput keep the pointers to them for as long
-- as the seat and the context live, so they are made once and never freed, and so are
-- the callbacks: they are the same for every seat, and take up a few words.
{-# NOINLINE seatListener #-}
seatListener :: Ptr SeatListener
seatListener = unsafePerformIO $ do
  enable <- wrapSeatCallback enableSeat
  disable <- wrapSeatCallback disableSeat
  table <- mallocBytes (#{size struct libseat_seat_listener})
  #{poke struct libseat_seat_listener, enable_seat} table enable
  #{poke struct libseat_seat_listener, disable_seat} table disable
  pure table

{-# NOINLINE inputInterface #-}
inputInterface :: Ptr InputInterface
inputInterface = unsafePerformIO $ do
  openCallback <- wrapOpenRestricted openRestricted
  closeCallback <- wrapCloseRestricted closeRestricted
  table <- mallocBytes (#{size struct libinput_interface})
  #{poke struct libinput_interface, open_restricted} table openCallback
  #{poke struct libinput_interface, close_restricted} table closeCallback
  pure table

errnoCode :: Errno -> CInt
errnoCode (Errno code) = code

eIOCode :: CInt
eIOCode = errnoCode eIO

-- Opening and closing -----------------------------------------------------------

-- | How long to wait for libseat to tell that the seat is active, in milliseconds
activationTimeout :: Int
activationTimeout = 5000

-- | Reads the events of libseat until it has said that the seat is active, or fails.
-- The error is the one which @errno@ had at the failure, or 'eTIMEDOUT'.
waitForActivation :: Context -> IO (Either Errno ())
waitForActivation context = go 0
  where
    go waited = do
      active <- readIORef (contextActive context)
      if active
        then pure (Right ())
        else do
          seat <- readIORef (contextSeat context)
          fd <- c_libseat_get_fd seat
          if fd < 0
            then Left <$> getErrno
            else do
              ready <- allocaBytes #{size struct pollfd} $ \watched -> do
                #{poke struct pollfd, fd} watched fd
                #{poke struct pollfd, events} watched (#{const POLLIN} :: CShort)
                #{poke struct pollfd, revents} watched (0 :: CShort)
                c_poll watched 1 100
              if ready < 0
                then do
                  failure <- getErrno
                  if failure == eINTR then go waited else pure (Left failure)
                else
                  if ready == 0
                    then
                      if waited + 100 >= activationTimeout
                        then pure (Left eTIMEDOUT)
                        else go (waited + 100)
                    else do
                      dispatched <- c_libseat_dispatch seat 0
                      if dispatched < 0 then Left <$> getErrno else go waited

-- | Opens a seat by its name, or the seat of the session. Fails with the error of
-- libseat, or of udev and libinput, if there is no seat or it does not become active.
open :: (MonadIO m) => Maybe String -> m (Either Errno (Ptr Libinput))
open name = liftIO $ do
  debug <- lookupEnv "HSLIBINPUT_DEBUG"
  -- The log of libseat goes nowhere unless a handler is set, and the handler is
  -- global to the process, so it is set only when HSLIBINPUT_DEBUG is.
  when (isJust debug) $ do
    c_libseat_set_log_handler logSeat
    c_libseat_set_log_level #{const LIBSEAT_LOG_LEVEL_DEBUG}
  context <- Context <$> newIORef nullPtr <*> newIORef nullPtr <*> newIORef nullPtr <*> newIORef False <*> newIORef []
  stable <- newStablePtr context
  let userData = castStablePtrToPtr stable
      -- The state of a failure is torn down, and the error is what it was before that
      failed failure = do
        closeContext stable
        pure (Left failure)
  seat <- c_libseat_open_seat seatListener userData
  writeIORef (contextSeat context) seat
  if seat == nullPtr
    then getErrno >>= failed
    else do
      activated <- waitForActivation context
      case activated of
        Left failure -> failed failure
        Right () -> do
          udev <- c_udev_new
          writeIORef (contextUdev context) udev
          if udev == nullPtr
            then failed eNOMEM
            else do
              input <- c_libinput_udev_create_context inputInterface userData udev
              writeIORef (contextInput context) input
              if input == nullPtr
                then failed eNOMEM
                else do
                  when (isJust debug) $ do
                    c_libinput_log_set_handler input logInput
                    c_libinput_log_set_priority input #{const LIBINPUT_LOG_PRIORITY_DEBUG}
                  -- The seat of the session, unless one is named
                  assigned <- case name of
                    Nothing -> c_libseat_seat_name seat >>= c_libinput_udev_assign_seat input
                    Just given -> withCString given (c_libinput_udev_assign_seat input)
                  if assigned < 0
                    then failed eINVAL
                    else pure (Right (castPtr userData))

-- | Closes the devices, the context and the seat, in that order: closing the context
-- closes the devices, which needs the seat.
closeContext :: StablePtr Context -> IO ()
closeContext stable = do
  context <- deRefStablePtr stable
  input <- readIORef (contextInput context)
  when (input /= nullPtr) $ () <$ c_libinput_unref input
  udev <- readIORef (contextUdev context)
  when (udev /= nullPtr) $ () <$ c_udev_unref udev
  seat <- readIORef (contextSeat context)
  when (seat /= nullPtr) $ () <$ c_libseat_close_seat seat
  -- The callbacks which the calls above made are over: nothing uses the state any more
  freeStablePtr stable

-- | Closes the devices and the seat.
close :: (MonadIO m) => Ptr Libinput -> m ()
close context = liftIO $ when (context /= nullPtr) $ closeContext (castPtrToStablePtr (castPtr context))

stateOf :: Ptr Libinput -> IO Context
stateOf = contextOf . castPtr

-- | The descriptor of libseat, which becomes readable when the seat is to be
-- enabled or disabled.
seatFd :: (MonadIO m) => Ptr Libinput -> m CInt
seatFd context = liftIO $ stateOf context >>= readIORef . contextSeat >>= c_libseat_get_fd

-- | The descriptor of libinput, which becomes readable when there are events.
inputFd :: (MonadIO m) => Ptr Libinput -> m CInt
inputFd context = liftIO $ stateOf context >>= readIORef . contextInput >>= c_libinput_get_fd

-- | Reads what is waiting on 'seatFd' and 'inputFd'. Call it when either is
-- readable, before 'nextKey'. Returns the error of libseat or libinput, if any.
dispatch :: (MonadIO m) => Ptr Libinput -> m (Either Errno ())
dispatch context = liftIO $ do
  state <- stateOf context
  seat <- readIORef (contextSeat state)
  input <- readIORef (contextInput state)
  fromSeat <- c_libseat_dispatch seat 0
  if fromSeat < 0
    then Left <$> getErrno
    else do
      result <- c_libinput_dispatch input
      pure (if result < 0 then Left (Errno (negate result)) else Right ())

-- | The next key event, if there is one. The events of other kinds (pointers, say)
-- are dropped.
nextKey :: (MonadIO m) => Ptr Libinput -> m (Maybe KeyEvent)
nextKey context = liftIO $ do
  input <- stateOf context >>= readIORef . contextInput
  let next = do
        event <- c_libinput_get_event input
        if event == nullPtr
          then pure Nothing
          else do
            kind <- c_libinput_event_get_type event
            if kind == #{const LIBINPUT_EVENT_KEYBOARD_KEY}
              then do
                keyboard <- c_libinput_event_get_keyboard_event event
                code <- c_libinput_event_keyboard_get_key keyboard
                state <- c_libinput_event_keyboard_get_key_state keyboard
                time <- c_libinput_event_keyboard_get_time keyboard
                c_libinput_event_destroy event
                pure (Just (KeyEvent code (state == #{const LIBINPUT_KEY_STATE_PRESSED}) time))
              else c_libinput_event_destroy event >> next
  next
