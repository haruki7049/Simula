{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE TupleSections #-}

-- | The parts of libwayland-server which a compositor is built on: the display,
-- its event loop, and the listeners on the signals of wlroots.
--
-- wlroots is not thread safe. Call everything from the one thread which owns the
-- display, and run 'eventLoopDispatch' on it as well, since the listeners run
-- inside of it.
module Wlroots.Wayland
  ( -- * Display
    Display,
    displayCreate,
    displayDestroy,
    displayDestroyClients,
    displayAddSocketAuto,
    displayGetEventLoop,
    displayFlushClients,

    -- * Event loop
    EventLoop,
    eventLoopDispatch,

    -- * Signals
    Signal,
    Listener,
    listen,
    unlisten,
    newSignal,
    emitSignal,
    freeSignal,
  )
where

import Control.Exception (SomeException, try)
import Control.Monad (unless)
import Control.Monad.IO.Unlift (MonadIO (..), MonadUnliftIO (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (FunPtr, Ptr, castPtr, freeHaskellFunPtr, nullPtr)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

-- | @struct wl_display@
data Display

-- | @struct wl_event_loop@
data EventLoop

-- | @struct wl_signal@. The type says what the pointer which comes with the signal
-- points to; @()@ for a signal which brings nothing of use.
data Signal a

foreign import ccall unsafe "wl_display_create"
  c_displayCreate :: IO (Ptr Display)

displayCreate :: (MonadIO m) => m (Ptr Display)
displayCreate = liftIO c_displayCreate

-- | Destroys the display, which emits the destroy signals of everything on it.
foreign import ccall safe "wl_display_destroy"
  c_displayDestroy :: Ptr Display -> IO ()

foreign import ccall safe "wl_display_destroy_clients"
  c_displayDestroyClients :: Ptr Display -> IO ()

foreign import ccall unsafe "wl_display_add_socket_auto"
  c_displayAddSocketAuto :: Ptr Display -> IO CString

foreign import ccall unsafe "wl_display_get_event_loop"
  c_displayGetEventLoop :: Ptr Display -> IO (Ptr EventLoop)

displayGetEventLoop :: (MonadIO m) => Ptr Display -> m (Ptr EventLoop)
displayGetEventLoop a = liftIO (c_displayGetEventLoop a)

foreign import ccall safe "wl_display_flush_clients"
  c_displayFlushClients :: Ptr Display -> IO ()

foreign import ccall safe "wl_event_loop_dispatch"
  c_eventLoopDispatch :: Ptr EventLoop -> CInt -> IO CInt

displayDestroy :: (MonadIO m) => Ptr Display -> m ()
displayDestroy display = liftIO $ c_displayDestroy display >> releaseCallbacks

displayDestroyClients :: (MonadIO m) => Ptr Display -> m ()
displayDestroyClients display = liftIO $ c_displayDestroyClients display >> releaseCallbacks

-- | Adds a socket with the first free name of @wayland-0@, @wayland-1@ and so on,
-- in @XDG_RUNTIME_DIR@. Returns its name.
displayAddSocketAuto :: (MonadIO m) => Ptr Display -> m (Maybe String)
displayAddSocketAuto display = liftIO $ do
  name <- c_displayAddSocketAuto display
  if name == nullPtr then pure Nothing else Just <$> peekCString name

-- | Sends the buffered events to the clients.
displayFlushClients :: (MonadIO m) => Ptr Display -> m ()
displayFlushClients display = liftIO $ c_displayFlushClients display >> releaseCallbacks

-- | Handles the events which are ready, waiting for at most the given number of
-- milliseconds (0: not at all, -1: until there is one). The listeners run in
-- here. Returns 0 on success.
eventLoopDispatch :: (MonadIO m) => Ptr EventLoop -> Int -> m Int
eventLoopDispatch loop timeout = liftIO $ do
  result <- c_eventLoopDispatch loop (fromIntegral timeout)
  releaseCallbacks
  pure (fromIntegral result)

-- Listeners -------------------------------------------------------------------

type Callback = Ptr () -> Ptr () -> IO ()

foreign import ccall "wrapper"
  wrapCallback :: Callback -> IO (FunPtr Callback)

foreign import ccall unsafe "hswlr_listen"
  c_listen :: Ptr (Signal a) -> FunPtr Callback -> Ptr () -> IO (Ptr ())

foreign import ccall unsafe "hswlr_unlisten"
  c_unlisten :: Ptr () -> IO ()

-- | A function which hears a signal, until it is removed with 'unlisten'.
data Listener = Listener (Ptr ()) (FunPtr Callback)

-- | The callbacks which are no longer needed. They are freed after the dispatch
-- which ran them, not while they run.
{-# NOINLINE unusedCallbacks #-}
unusedCallbacks :: IORef [FunPtr Callback]
unusedCallbacks = unsafePerformIO (newIORef [])

releaseCallbacks :: IO ()
releaseCallbacks = do
  callbacks <- atomicModifyIORef' unusedCallbacks ([],)
  mapM_ freeHaskellFunPtr callbacks

-- | Runs the action with the data of the signal every time the signal is
-- emitted, in the monad of the caller, which has to allow running it from the
-- thread which emits. A Haskell exception in the action is reported and dropped, since it
-- could not cross into C.
listen :: (MonadUnliftIO m) => Ptr (Signal a) -> (Ptr a -> m ()) -> m Listener
listen signal action = withRunInIO $ \run -> do
  callback <- wrapCallback $ \_ payload -> do
    result <- try (run (action (castPtr payload)))
    case result of
      Left exception -> hPutStrLn stderr ("[hswlroots] listener failed: " ++ show (exception :: SomeException))
      Right () -> pure ()
  raw <- c_listen signal callback nullPtr
  unless (raw /= nullPtr) $ ioError (userError "hswlroots: out of memory")
  pure (Listener raw callback)

-- | Stops listening. Allowed inside of the action of the listener itself.
unlisten :: (MonadIO m) => Listener -> m ()
unlisten (Listener raw callback) = liftIO $ do
  c_unlisten raw
  atomicModifyIORef' unusedCallbacks (\old -> (callback : old, ()))

-- Signals of our own, which have no owner in wlroots ----------------------------

foreign import ccall unsafe "hswlr_signal_new"
  c_newSignal :: IO (Ptr (Signal a))

newSignal :: (MonadIO m) => m (Ptr (Signal a))
newSignal = liftIO c_newSignal

foreign import ccall safe "hswlr_signal_emit"
  c_emitSignal :: Ptr (Signal a) -> Ptr () -> IO ()

foreign import ccall unsafe "hswlr_signal_free"
  c_freeSignal :: Ptr (Signal a) -> IO ()

freeSignal :: (MonadIO m) => Ptr (Signal a) -> m ()
freeSignal a = liftIO (c_freeSignal a)

-- | Emits the signal, with the pointer as its data.
emitSignal :: (MonadIO m) => Ptr (Signal a) -> Ptr a -> m ()
emitSignal signal payload = liftIO $ c_emitSignal signal (castPtr payload) >> releaseCallbacks
