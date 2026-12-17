{-# LANGUAGE CApiFFI #-}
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
    FdSource,
    addReadable,
    removeSource,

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

#include <wayland-server-core.h>

import Control.Monad.IO.Unlift (MonadIO (..), MonadUnliftIO (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Foreign.C.String (CString, peekCString)
import Data.Word (Word32)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (callocBytes, free)
import Foreign.Ptr (FunPtr, Ptr, castPtr, freeHaskellFunPtr, nullPtr, plusPtr)
import Foreign.Storable (pokeByteOff)
import System.IO.Unsafe (unsafePerformIO)
import Wlroots.Internal (guarded)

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

-- File descriptors ------------------------------------------------------------

-- | @wl_event_loop_fd_func_t@
type FdNotify = CInt -> Word32 -> Ptr () -> IO CInt

foreign import ccall "wrapper"
  wrapFdNotify :: FdNotify -> IO (FunPtr FdNotify)

foreign import capi unsafe "wayland-server-core.h wl_event_loop_add_fd"
  c_eventLoopAddFd :: Ptr EventLoop -> CInt -> Word32 -> FunPtr FdNotify -> Ptr () -> IO (Ptr ())

foreign import capi unsafe "wayland-server-core.h wl_event_source_remove"
  c_eventSourceRemove :: Ptr () -> IO CInt

-- | A descriptor which the event loop watches, until it is removed with 'removeSource'.
data FdSource = FdSource (Ptr ()) (FunPtr FdNotify)

{-# NOINLINE unusedFdCallbacks #-}
unusedFdCallbacks :: IORef [FunPtr FdNotify]
unusedFdCallbacks = unsafePerformIO (newIORef [])

-- | Runs the action, once the event loop which dispatches it has a descriptor which can be read
-- (a sync file can, when its fence is signalled), and every time after that until the source is
-- removed, which the action is allowed to do itself. Nothing if the loop does not take the
-- descriptor. A Haskell exception in the action is reported and dropped.
addReadable :: (MonadUnliftIO m) => Ptr EventLoop -> Int -> m () -> m (Maybe FdSource)
addReadable loop fd action = withRunInIO $ \run -> do
  callback <- wrapFdNotify $ \_ _ _ -> guarded "fd source" 0 (run action >> pure 0)
  source <- c_eventLoopAddFd loop (fromIntegral fd) #{const WL_EVENT_READABLE} callback nullPtr
  if source == nullPtr
    then freeHaskellFunPtr callback >> pure Nothing
    else pure (Just (FdSource source callback))

-- | Stops watching. Allowed inside of the action of the source itself; the callback is freed after
-- the dispatch which ran it.
removeSource :: (MonadIO m) => FdSource -> m ()
removeSource (FdSource source callback) = liftIO $ do
  _ <- c_eventSourceRemove source
  atomicModifyIORef' unusedFdCallbacks (\old -> (callback : old, ()))

-- Listeners -------------------------------------------------------------------

-- | What libwayland calls when a signal is emitted: @wl_notify_func_t@.
type Notify = Ptr () -> Ptr () -> IO ()

foreign import ccall "wrapper"
  wrapNotify :: Notify -> IO (FunPtr Notify)

foreign import capi unsafe "wayland-server-core.h wl_signal_add"
  c_signalAdd :: Ptr (Signal a) -> Ptr () -> IO ()

foreign import capi unsafe "wayland-server-core.h wl_signal_init"
  c_signalInit :: Ptr (Signal a) -> IO ()

-- Safe, as the listeners of the signal are Haskell.
foreign import capi safe "wayland-server-core.h wl_signal_emit"
  c_signalEmit :: Ptr (Signal a) -> Ptr () -> IO ()

foreign import capi unsafe "wayland-server-core.h wl_list_remove"
  c_listRemove :: Ptr () -> IO ()

-- | A function which hears a signal, until it is removed with 'unlisten'. The pointer is a
-- @struct wl_listener@ which is linked into the signal, and whose @notify@ is the callback.
data Listener = Listener (Ptr ()) (FunPtr Notify)

-- | The callbacks which are no longer needed. They are freed after the dispatch
-- which ran them, not while they run.
{-# NOINLINE unusedCallbacks #-}
unusedCallbacks :: IORef [FunPtr Notify]
unusedCallbacks = unsafePerformIO (newIORef [])

releaseCallbacks :: IO ()
releaseCallbacks = do
  callbacks <- atomicModifyIORef' unusedCallbacks ([],)
  mapM_ freeHaskellFunPtr callbacks
  fdCallbacks <- atomicModifyIORef' unusedFdCallbacks ([],)
  mapM_ freeHaskellFunPtr fdCallbacks

-- | Runs the action with the data of the signal every time the signal is
-- emitted, in the monad of the caller, which has to allow running it from the
-- thread which emits. A Haskell exception in the action is reported and dropped, since it
-- could not cross into C.
listen :: (MonadUnliftIO m) => Ptr (Signal a) -> (Ptr a -> m ()) -> m Listener
listen signal action = withRunInIO $ \run -> do
  callback <- wrapNotify $ \_ payload -> guarded "listener" () (run (action (castPtr payload)))
  raw <- callocBytes #{size struct wl_listener}
  #{poke struct wl_listener, notify} raw callback
  c_signalAdd signal raw
  pure (Listener raw callback)

-- | Stops listening. Allowed inside of the action of the listener itself: a signal goes
-- through its listeners in a way which allows one to remove itself, and the memory of the
-- listener is freed after the callback has returned to libwayland only in so far as
-- libwayland has already taken the next listener, which it does before it calls this one.
unlisten :: (MonadIO m) => Listener -> m ()
unlisten (Listener raw callback) = liftIO $ do
  c_listRemove (raw `plusPtr` #{offset struct wl_listener, link})
  free raw
  atomicModifyIORef' unusedCallbacks (\old -> (callback : old, ()))

-- Signals of our own, which have no owner in wlroots ----------------------------

newSignal :: (MonadIO m) => m (Ptr (Signal a))
newSignal = liftIO $ do
  signal <- callocBytes #{size struct wl_signal}
  c_signalInit signal
  pure signal

freeSignal :: (MonadIO m) => Ptr (Signal a) -> m ()
freeSignal a = liftIO (free a)

-- | Emits the signal, with the pointer as its data.
emitSignal :: (MonadIO m) => Ptr (Signal a) -> Ptr a -> m ()
emitSignal signal payload = liftIO $ c_signalEmit signal (castPtr payload) >> releaseCallbacks
