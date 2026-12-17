{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Keeping the first buffer of a surface, for a compositor which has no renderer.
--
-- Without a renderer, the buffer of a surface lives only while the listeners of its
-- commit run. wlroots tells of a subsurface when the commit of its parent adds it,
-- which is after the subsurface has committed its first buffer, so a listener put
-- on the subsurface then has missed that buffer. So the latest buffer of every
-- surface is kept from its creation, until the compositor takes it with 'takeKept',
-- which also ends the keeping.
--
-- Not exported by the package: "Wlroots.Compositor" and "Wlroots.Buffer" give the two
-- halves of it their types.
module Wlroots.Keeper
  ( keepBuffers,
    takeKept,
  )
where

#include <wlr/types/wlr_compositor.h>
#include <wayland-server-core.h>

import Control.Monad (when)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (callocBytes, free)
import Foreign.Ptr (FunPtr, Ptr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import System.IO.Unsafe (unsafePerformIO)
import Wlroots.Internal (containerOf, guarded)

-- | @wl_notify_func_t@
type Notify = Ptr () -> Ptr () -> IO ()

foreign import ccall "wrapper"
  wrapNotify :: Notify -> IO (FunPtr Notify)

foreign import capi unsafe "wayland-server-core.h wl_signal_add"
  c_signalAdd :: Ptr () -> Ptr () -> IO ()

foreign import capi unsafe "wayland-server-core.h wl_list_remove"
  c_listRemove :: Ptr () -> IO ()

foreign import capi unsafe "wayland-server-core.h wl_list_init"
  c_listInit :: Ptr () -> IO ()

foreign import capi unsafe "wlr/types/wlr_buffer.h wlr_buffer_lock"
  c_bufferLock :: Ptr () -> IO (Ptr ())

-- Safe: the destruction of a buffer emits a signal, which a Haskell listener may hear.
foreign import capi safe "wlr/types/wlr_buffer.h wlr_buffer_unlock"
  c_bufferUnlock :: Ptr () -> IO ()

listenerSize :: Int
listenerSize = #{size struct wl_listener}

-- | The memory of a keeper: the listener on the commits, the listener on the destruction
-- of the surface (both at fixed places, so that the keeper is found from either), and
-- then the surface, the buffer which is kept, and whether it has been taken.
keeperCommit, keeperDestroy, keeperSurface, keeperKept, keeperTaken, keeperSize :: Int
keeperCommit = 0
keeperDestroy = listenerSize
keeperSurface = 2 * listenerSize
keeperKept = keeperSurface + 8
keeperTaken = keeperKept + 8
keeperSize = keeperTaken + 8

-- | The memory of a tracker: the listeners on the new surfaces of the compositor and on its
-- destruction.
trackerNewSurface, trackerDestroy, trackerSize :: Int
trackerNewSurface = 0
trackerDestroy = listenerSize
trackerSize = 2 * listenerSize

surfaceCommitSignal, surfaceDestroySignal, surfaceCurrentBuffer, surfaceData :: Int
surfaceCommitSignal = #{offset struct wlr_surface, events.commit}
surfaceDestroySignal = #{offset struct wlr_surface, events.destroy}
surfaceCurrentBuffer = #{offset struct wlr_surface, current.buffer}
surfaceData = #{offset struct wlr_surface, data}

-- | The callbacks are the same for every surface, so they are made once and never
-- freed: a few words for the life of the process.
{-# NOINLINE onCommit #-}
onCommit :: FunPtr Notify
onCommit = unsafePerformIO $ wrapNotify $ \listener _ -> guarded "keeper commit" () $ do
  let keeper = containerOf listener keeperCommit :: Ptr ()
  surface <- peekByteOff keeper keeperSurface :: IO (Ptr ())
  current <- peekByteOff surface surfaceCurrentBuffer :: IO (Ptr ())
  before <- peekByteOff keeper keeperKept :: IO (Ptr ())
  when (current /= before) $ do
    kept <- if current == nullPtr then pure nullPtr else c_bufferLock current
    pokeByteOff keeper keeperKept kept
    when (before /= nullPtr) $ c_bufferUnlock before

{-# NOINLINE onSurfaceDestroy #-}
onSurfaceDestroy :: FunPtr Notify
onSurfaceDestroy = unsafePerformIO $ wrapNotify $ \listener _ -> guarded "keeper destroy" () $ do
  let keeper = containerOf listener keeperDestroy :: Ptr ()
  surface <- peekByteOff keeper keeperSurface :: IO (Ptr ())
  kept <- peekByteOff keeper keeperKept :: IO (Ptr ())
  c_listRemove (keeper `plusPtr` keeperCommit)
  c_listRemove (keeper `plusPtr` keeperDestroy)
  pokeByteOff surface surfaceData (nullPtr :: Ptr ())
  -- The keeper is gone before the buffer is let go of, which may call into Haskell again
  free keeper
  when (kept /= nullPtr) $ c_bufferUnlock kept

{-# NOINLINE onNewSurface #-}
onNewSurface :: FunPtr Notify
onNewSurface = unsafePerformIO $ wrapNotify $ \_ surface -> guarded "tracker new surface" () $ do
  keeper <- callocBytes keeperSize :: IO (Ptr ())
  pokeByteOff keeper (keeperCommit + #{offset struct wl_listener, notify}) onCommit
  pokeByteOff keeper (keeperDestroy + #{offset struct wl_listener, notify}) onSurfaceDestroy
  pokeByteOff keeper keeperSurface surface
  c_signalAdd (surface `plusPtr` surfaceCommitSignal) (keeper `plusPtr` keeperCommit)
  c_signalAdd (surface `plusPtr` surfaceDestroySignal) (keeper `plusPtr` keeperDestroy)
  pokeByteOff surface surfaceData keeper

{-# NOINLINE onCompositorDestroy #-}
onCompositorDestroy :: FunPtr Notify
onCompositorDestroy = unsafePerformIO $ wrapNotify $ \listener _ -> guarded "tracker destroy" () $ do
  let tracker = containerOf listener trackerDestroy :: Ptr ()
  c_listRemove (tracker `plusPtr` trackerNewSurface)
  c_listRemove (tracker `plusPtr` trackerDestroy)
  free tracker

-- | Starts keeping the latest buffer of every surface which the compositor makes.
-- Returns whether it worked.
keepBuffers :: Ptr () -> IO Bool
keepBuffers compositor = guarded "keepBuffers" False $ do
  tracker <- callocBytes trackerSize :: IO (Ptr ())
  pokeByteOff tracker (trackerNewSurface + #{offset struct wl_listener, notify}) onNewSurface
  pokeByteOff tracker (trackerDestroy + #{offset struct wl_listener, notify}) onCompositorDestroy
  c_signalAdd (compositor `plusPtr` #{offset struct wlr_compositor, events.new_surface}) (tracker `plusPtr` trackerNewSurface)
  c_signalAdd (compositor `plusPtr` #{offset struct wlr_compositor, events.destroy}) (tracker `plusPtr` trackerDestroy)
  pure True

-- | The buffer which was kept last, locked for the caller, who unlocks it. Null if there
-- is none. The surface is not kept any more after this.
takeKept :: Ptr () -> IO (Ptr ())
takeKept surface = do
  keeper <- peekByteOff surface surfaceData :: IO (Ptr ())
  taken <- if keeper == nullPtr then pure 1 else peekByteOff keeper keeperTaken :: IO CInt
  if keeper == nullPtr || taken /= 0
    then pure nullPtr
    else do
      pokeByteOff keeper keeperTaken (1 :: CInt)
      -- From now on commits are ignored: the listener only compares with the kept one
      c_listRemove (keeper `plusPtr` keeperCommit)
      c_listInit (keeper `plusPtr` keeperCommit)
      kept <- peekByteOff keeper keeperKept :: IO (Ptr ())
      pokeByteOff keeper keeperKept (nullPtr :: Ptr ())
      pure kept
