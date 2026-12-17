{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | The @keyboard-shortcuts-inhibit@ protocol, as a client of the compositor which
-- the program runs under. A client which has an inhibitor, and the focus, keeps the
-- compositor from taking the keys and the mouse buttons for its own shortcuts, so
-- that a program which is used with a headset on gets all of them.
--
-- The display and the surface are those of the window of the program, which the
-- engine makes; this module only talks to the compositor through them.
--
-- The display is the one the engine uses, and the engine reads it on a thread of its
-- own. The objects made here live on a queue of events of their own, so that no event
-- of ours is read by the engine and none of the engine's by us. Waiting for the answer of
-- the compositor (a round trip on that queue) runs the listeners of this module, which are
-- Haskell, so those calls are @safe@.
--
-- The code which @wayland-scanner@ makes of the protocol (the interfaces) is compiled in
-- @cbits/shortcuts_inhibit.c@; the rest is here.
module Wlroots.ShortcutsInhibit
  ( Shortcuts,
    shortcutsNew,
    shortcutsInhibit,
    shortcutsRelease,
  )
where

#include <wayland-client.h>
#include "keyboard-shortcuts-inhibit-unstable-v1-client-protocol.h"

import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO (..))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Word (Word32)
import Foreign.C.String (CString, peekCString)
import Foreign.Marshal.Alloc (callocBytes)
import Foreign.Ptr (FunPtr, Ptr, castPtr, nullPtr)
import Foreign.StablePtr (castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, newStablePtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import System.IO.Unsafe (unsafePerformIO)
import Wlroots.Internal (guarded)

-- | What is needed to ask for an inhibitor: a seat and the manager of inhibitors. It is a
-- 'StablePtr' to the state, which the listeners get back as their user data. It lives as long
-- as the process: there is no way to give it up.
data Shortcuts

data State = State
  { stateDisplay :: Ptr (),
    stateQueue :: Ptr (),
    stateSeat :: IORef (Ptr ()),
    stateManager :: IORef (Ptr ()),
    stateInhibitor :: IORef (Ptr ()),
    -- | Whether the compositor has said that the inhibitor is in force, which it does
    -- while the surface has the focus
    stateActive :: IORef Bool
  }

-- Foreign functions: unsafe when nothing is read from the display, and so no listener runs.

foreign import capi unsafe "wayland-client.h wl_display_create_queue"
  c_displayCreateQueue :: Ptr () -> IO (Ptr ())

foreign import capi unsafe "wayland-client.h wl_event_queue_destroy"
  c_eventQueueDestroy :: Ptr () -> IO ()

foreign import capi unsafe "wayland-client.h wl_proxy_create_wrapper"
  c_proxyCreateWrapper :: Ptr () -> IO (Ptr ())

foreign import capi unsafe "wayland-client.h wl_proxy_wrapper_destroy"
  c_proxyWrapperDestroy :: Ptr () -> IO ()

foreign import capi unsafe "wayland-client.h wl_proxy_set_queue"
  c_proxySetQueue :: Ptr () -> Ptr () -> IO ()

foreign import capi unsafe "wayland-client.h wl_display_get_registry"
  c_displayGetRegistry :: Ptr () -> IO (Ptr ())

foreign import capi unsafe "wayland-client.h wl_registry_add_listener"
  c_registryAddListener :: Ptr () -> Ptr () -> Ptr () -> IO Int

foreign import capi unsafe "wayland-client.h wl_registry_bind"
  c_registryBind :: Ptr () -> Word32 -> Ptr () -> Word32 -> IO (Ptr ())

foreign import capi unsafe "wayland-client.h wl_registry_destroy"
  c_registryDestroy :: Ptr () -> IO ()

foreign import capi unsafe "wayland-client.h wl_seat_destroy"
  c_seatDestroy :: Ptr () -> IO ()

foreign import capi unsafe "wayland-client.h wl_display_flush"
  c_displayFlush :: Ptr () -> IO Int

-- Safe: it reads the display, and the listeners which it runs are Haskell.
foreign import capi safe "wayland-client.h wl_display_roundtrip_queue"
  c_displayRoundtripQueue :: Ptr () -> Ptr () -> IO Int

foreign import capi unsafe "keyboard-shortcuts-inhibit-unstable-v1-client-protocol.h zwp_keyboard_shortcuts_inhibit_manager_v1_destroy"
  c_managerDestroy :: Ptr () -> IO ()

foreign import capi unsafe "keyboard-shortcuts-inhibit-unstable-v1-client-protocol.h zwp_keyboard_shortcuts_inhibit_manager_v1_inhibit_shortcuts"
  c_managerInhibitShortcuts :: Ptr () -> Ptr () -> Ptr () -> IO (Ptr ())

foreign import capi unsafe "keyboard-shortcuts-inhibit-unstable-v1-client-protocol.h zwp_keyboard_shortcuts_inhibitor_v1_add_listener"
  c_inhibitorAddListener :: Ptr () -> Ptr () -> Ptr () -> IO Int

foreign import capi unsafe "keyboard-shortcuts-inhibit-unstable-v1-client-protocol.h zwp_keyboard_shortcuts_inhibitor_v1_destroy"
  c_inhibitorDestroy :: Ptr () -> IO ()

-- | The interfaces, whose addresses are what the binding of a global is told. The first is
-- in libwayland, the second in the code which wayland-scanner made.
foreign import ccall unsafe "&wl_seat_interface"
  seatInterface :: Ptr ()

foreign import ccall unsafe "&zwp_keyboard_shortcuts_inhibit_manager_v1_interface"
  managerInterface :: Ptr ()

-- Listeners ---------------------------------------------------------------------

stateOf :: Ptr () -> IO State
stateOf = deRefStablePtr . castPtrToStablePtr

interfaceName :: Ptr () -> IO String
interfaceName interface = (peekByteOff interface #{offset struct wl_interface, name} :: IO CString) >>= peekCString

type Global = Ptr () -> Ptr () -> Word32 -> CString -> Word32 -> IO ()

type GlobalRemove = Ptr () -> Ptr () -> Word32 -> IO ()

type Inhibitor = Ptr () -> Ptr () -> IO ()

foreign import ccall "wrapper"
  wrapGlobal :: Global -> IO (FunPtr Global)

foreign import ccall "wrapper"
  wrapGlobalRemove :: GlobalRemove -> IO (FunPtr GlobalRemove)

foreign import ccall "wrapper"
  wrapInhibitor :: Inhibitor -> IO (FunPtr Inhibitor)

-- | The tables of listeners are the same for every state, so they are made once, and never freed.
{-# NOINLINE registryListener #-}
registryListener :: Ptr ()
registryListener = unsafePerformIO $ do
  table <- callocBytes #{size struct wl_registry_listener}
  global <- wrapGlobal $ \userData registry name interface _version -> guarded "registry global" () $ do
    state <- stateOf userData
    text <- peekCString interface
    wanted <- interfaceName seatInterface
    managerName <- interfaceName managerInterface
    seat <- readIORef (stateSeat state)
    if text == wanted && seat == nullPtr
      then c_registryBind registry name seatInterface 1 >>= writeIORef (stateSeat state)
      else when (text == managerName) $ c_registryBind registry name managerInterface 1 >>= writeIORef (stateManager state)
  remove <- wrapGlobalRemove $ \_ _ _ -> pure ()
  pokeByteOff table #{offset struct wl_registry_listener, global} global
  pokeByteOff table #{offset struct wl_registry_listener, global_remove} remove
  pure table

{-# NOINLINE inhibitorListener #-}
inhibitorListener :: Ptr ()
inhibitorListener = unsafePerformIO $ do
  table <- callocBytes #{size struct zwp_keyboard_shortcuts_inhibitor_v1_listener}
  active <- wrapInhibitor $ \userData _ -> guarded "inhibitor active" () $ stateOf userData >>= \state -> writeIORef (stateActive state) True
  inactive <- wrapInhibitor $ \userData _ -> guarded "inhibitor inactive" () $ stateOf userData >>= \state -> writeIORef (stateActive state) False
  pokeByteOff table #{offset struct zwp_keyboard_shortcuts_inhibitor_v1_listener, active} active
  pokeByteOff table #{offset struct zwp_keyboard_shortcuts_inhibitor_v1_listener, inactive} inactive
  pure table

-- The API --------------------------------------------------------------------------

-- | Looks for the manager of inhibitors and a seat on the @wl_display@. Null if the
-- compositor has no such protocol.
shortcutsNew :: (MonadIO m) => Ptr () -> m (Ptr Shortcuts)
shortcutsNew display = liftIO $ do
  queue <- c_displayCreateQueue display
  seat <- newIORef nullPtr
  manager <- newIORef nullPtr
  inhibitor <- newIORef nullPtr
  active <- newIORef False
  let state = State display queue seat manager inhibitor active
      failed = do
        readIORef manager >>= \found -> when (found /= nullPtr) (c_managerDestroy found)
        readIORef seat >>= \found -> when (found /= nullPtr) (c_seatDestroy found)
        when (queue /= nullPtr) $ c_eventQueueDestroy queue
        pure nullPtr
  wrapper <- if queue == nullPtr then pure nullPtr else c_proxyCreateWrapper display
  if queue == nullPtr || wrapper == nullPtr
    then failed
    else do
      c_proxySetQueue wrapper queue
      registry <- c_displayGetRegistry wrapper
      c_proxyWrapperDestroy wrapper
      if registry == nullPtr
        then failed
        else do
          stable <- newStablePtr state
          _ <- c_registryAddListener registry registryListener (castStablePtrToPtr stable)
          -- The globals come with the first round trip
          _ <- c_displayRoundtripQueue display queue
          c_registryDestroy registry
          foundSeat <- readIORef seat
          foundManager <- readIORef manager
          if foundSeat == nullPtr || foundManager == nullPtr
            then failed
            else pure (castPtr (castStablePtrToPtr stable))

-- | Asks the compositor to leave the shortcuts to the @wl_surface@ while it has the
-- focus, and waits for its answer. True if the inhibitor is in force already; if the
-- surface does not have the focus yet, it is when it does. Asking again while an
-- inhibitor is there asks nothing new, and gives its state.
shortcutsInhibit :: (MonadIO m) => Ptr Shortcuts -> Ptr () -> m Bool
shortcutsInhibit shortcuts surface = liftIO $ do
  state <- stateOf (castPtr shortcuts)
  current <- readIORef (stateInhibitor state)
  when (current == nullPtr) $ do
    manager <- readIORef (stateManager state)
    seat <- readIORef (stateSeat state)
    made <- c_managerInhibitShortcuts manager surface seat
    writeIORef (stateInhibitor state) made
    _ <- c_inhibitorAddListener made inhibitorListener (castPtr shortcuts)
    pure ()
  -- The answer comes with a round trip
  _ <- c_displayRoundtripQueue (stateDisplay state) (stateQueue state)
  readIORef (stateActive state)

-- | Gives the shortcuts back to the compositor.
shortcutsRelease :: (MonadIO m) => Ptr Shortcuts -> m ()
shortcutsRelease shortcuts = liftIO $ do
  state <- stateOf (castPtr shortcuts)
  current <- readIORef (stateInhibitor state)
  when (current /= nullPtr) $ do
    c_inhibitorDestroy current
    writeIORef (stateInhibitor state) nullPtr
    writeIORef (stateActive state) False
    _ <- c_displayFlush (stateDisplay state)
    pure ()
