{-# LANGUAGE ForeignFunctionInterface #-}

-- | The keyboards of a seat, read with libinput. The devices are opened through
-- libseat, so that a user who is not in the group of the devices can read them when
-- logind or seatd gives them out, as a compositor does.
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

import Control.Monad.IO.Class (MonadIO (..))
import Data.Word (Word32)
import Foreign.C.Error (Errno (..), getErrno)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)

-- | @struct hslibinput@: a seat of libseat, and a libinput context on it.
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

foreign import ccall unsafe "hslibinput_open"
  c_open :: CString -> IO (Ptr Libinput)

foreign import ccall unsafe "hslibinput_close"
  c_close :: Ptr Libinput -> IO ()

foreign import ccall unsafe "hslibinput_seat_fd"
  c_seatFd :: Ptr Libinput -> IO CInt

foreign import ccall unsafe "hslibinput_input_fd"
  c_inputFd :: Ptr Libinput -> IO CInt

foreign import ccall unsafe "hslibinput_dispatch"
  c_dispatch :: Ptr Libinput -> IO CInt

foreign import ccall unsafe "hslibinput_next_key"
  c_nextKey :: Ptr Libinput -> Ptr Word32 -> Ptr CInt -> Ptr Word32 -> IO CInt

-- | Opens a seat by its name, or the seat of the session. Fails with the error of
-- libseat, or of udev and libinput, if there is no seat or it does not become active.
open :: (MonadIO m) => Maybe String -> m (Either Errno (Ptr Libinput))
open name = liftIO $ do
  context <- maybe (c_open nullPtr) (`withCString` c_open) name
  if context == nullPtr
    then Left <$> getErrno
    else pure (Right context)

-- | Closes the devices and the seat.
close :: (MonadIO m) => Ptr Libinput -> m ()
close = liftIO . c_close

-- | The descriptor of libseat, which becomes readable when the seat is to be
-- enabled or disabled.
seatFd :: (MonadIO m) => Ptr Libinput -> m CInt
seatFd = liftIO . c_seatFd

-- | The descriptor of libinput, which becomes readable when there are events.
inputFd :: (MonadIO m) => Ptr Libinput -> m CInt
inputFd = liftIO . c_inputFd

-- | Reads what is waiting on 'seatFd' and 'inputFd'. Call it when either is
-- readable, before 'nextKey'. Returns the error of libseat or libinput, if any.
dispatch :: (MonadIO m) => Ptr Libinput -> m (Either Errno ())
dispatch context = liftIO $ do
  result <- c_dispatch context
  pure (if result < 0 then Left (Errno (negate result)) else Right ())

-- | The next key event, if there is one. The events of other kinds (pointers, say)
-- are dropped.
nextKey :: (MonadIO m) => Ptr Libinput -> m (Maybe KeyEvent)
nextKey context = liftIO $
  alloca $ \code -> alloca $ \pressed -> alloca $ \time -> do
    found <- c_nextKey context code pressed time
    if found == 0
      then pure Nothing
      else do
        keyCode' <- peek code
        state <- peek pressed
        keyTime' <- peek time
        pure (Just (KeyEvent keyCode' (state /= 0) keyTime'))
