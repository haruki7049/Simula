{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Explicit synchronization (@wp_linux_drm_syncobj_v1@). A client which draws with a GPU hands
-- over, with a buffer, a point of a timeline of the GPU which is signalled when it has finished
-- drawing on it (the acquire point), and is told by another point (the release point) when the
-- compositor has finished reading it. Neither depends on the fences which the kernel keeps with the
-- buffer, which include those of the jobs of whoever reads it.
module Wlroots.SyncObj
  ( syncobjManagerCreate,
    surfaceAcquireFence,
    signalRelease,
    fenceSignalled,
  )
where

#include <poll.h>
#include <wlr/types/wlr_linux_drm_syncobj_v1.h>

import Control.Monad.IO.Class (MonadIO (..))
import Data.Word (Word32, Word64)
import Foreign.C.Types (CBool (..), CInt (..), CShort (..), CULong (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import Wlroots.Buffer (Buffer)
import Wlroots.Compositor (Surface)
import Wlroots.Wayland (Display)

foreign import capi unsafe "wlr/types/wlr_linux_drm_syncobj_v1.h wlr_linux_drm_syncobj_manager_v1_create"
  c_managerCreate :: Ptr Display -> Word32 -> CInt -> IO (Ptr ())

foreign import capi unsafe "wlr/types/wlr_linux_drm_syncobj_v1.h wlr_linux_drm_syncobj_v1_get_surface_state"
  c_surfaceState :: Ptr Surface -> IO (Ptr ())

foreign import capi unsafe "wlr/render/drm_syncobj.h wlr_drm_syncobj_timeline_export_sync_file"
  c_exportSyncFile :: Ptr () -> Word64 -> IO CInt

-- Safe: it listens to the buffer, and the release is a signal which Haskell may hear.
foreign import capi safe "wlr/types/wlr_linux_drm_syncobj_v1.h wlr_linux_drm_syncobj_v1_state_signal_release_with_buffer"
  c_signalRelease :: Ptr () -> Ptr Buffer -> IO CBool

foreign import capi unsafe "poll.h poll"
  c_poll :: Ptr () -> CULong -> CInt -> IO CInt

-- | Offers explicit synchronization to the clients, on the DRM device whose descriptor is given (the
-- descriptor has to stay open as long as the display does). Returns whether it is offered.
syncobjManagerCreate :: (MonadIO m) => Ptr Display -> Int -> m Bool
syncobjManagerCreate display drmFd = liftIO $ (/= nullPtr) <$> c_managerCreate display 1 (fromIntegral drmFd)

-- | The acquire point which the latest commit of the surface came with, as a sync file which can be
-- read once the point is signalled; the caller closes it. Nothing when the client does not use explicit
-- synchronization, or the point cannot be turned into a sync file (it is not there yet).
surfaceAcquireFence :: (MonadIO m) => Ptr Surface -> m (Maybe Int)
surfaceAcquireFence surface = liftIO $ do
  state <- c_surfaceState surface
  if state == nullPtr
    then pure Nothing
    else do
      timeline <- peekByteOff state #{offset struct wlr_linux_drm_syncobj_surface_v1_state, acquire_timeline} :: IO (Ptr ())
      point <- peekByteOff state #{offset struct wlr_linux_drm_syncobj_surface_v1_state, acquire_point} :: IO Word64
      if timeline == nullPtr
        then pure Nothing
        else do
          fd <- c_exportSyncFile timeline point
          pure (if fd < 0 then Nothing else Just (fromIntegral fd))

-- | Has the release point of the latest commit of the surface signalled once the buffer is let go of.
-- Does nothing for a client which does not use explicit synchronization. Returns whether it was set up.
signalRelease :: (MonadIO m) => Ptr Surface -> Ptr Buffer -> m Bool
signalRelease surface buffer = liftIO $ do
  state <- c_surfaceState surface
  if state == nullPtr
    then pure False
    else (/= 0) <$> c_signalRelease state buffer

-- | Whether the fence of a sync file is signalled, without waiting.
fenceSignalled :: (MonadIO m) => Int -> m Bool
fenceSignalled fd = liftIO $ allocaBytes #{size struct pollfd} $ \watched -> do
  fillBytes watched 0 #{size struct pollfd}
  pokeByteOff watched #{offset struct pollfd, fd} (fromIntegral fd :: CInt)
  pokeByteOff watched #{offset struct pollfd, events} (#{const POLLIN} :: CShort)
  (/= 0) <$> c_poll watched 1 0
