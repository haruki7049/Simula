{-# LANGUAGE ForeignFunctionInterface #-}

-- | The compositor global and the surfaces of the clients.
module Wlroots.Compositor
  ( Compositor,
    compositorCreate,
    subcompositorCreate,
    dataDeviceManagerCreate,

    -- * Surfaces
    Surface,
    surfaceCommit,
    surfaceMap,
    surfaceUnmap,
    surfaceDestroy,
    surfaceMapped,
    surfaceSendFrameDone,
    surfaceTextureSize,
    surfaceReadRgba,
  )
where

import Control.Monad.IO.Class (MonadIO (..))
import Data.Word (Word32, Word8)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peek)
import Wlroots.Render (Renderer)
import Wlroots.Wayland (Display, Signal)

-- | @struct wlr_compositor@
data Compositor

-- | @struct wlr_surface@
data Surface

foreign import ccall unsafe "wlr_compositor_create"
  c_compositorCreate :: Ptr Display -> Word32 -> Ptr Renderer -> IO (Ptr Compositor)

-- | Creates the @wl_compositor@ global. With a renderer, the buffers of the
-- surfaces are made into textures on commit.
compositorCreate :: (MonadIO m) => Ptr Display -> Word32 -> Ptr Renderer -> m (Ptr Compositor)
compositorCreate a b c = liftIO (c_compositorCreate a b c)

foreign import ccall unsafe "wlr_subcompositor_create"
  c_subcompositorCreate :: Ptr Display -> IO (Ptr ())

-- | Creates the @wl_subcompositor@ global, for the clients which use subsurfaces.
subcompositorCreate :: (MonadIO m) => Ptr Display -> m (Ptr ())
subcompositorCreate a = liftIO (c_subcompositorCreate a)

foreign import ccall unsafe "wlr_data_device_manager_create"
  c_dataDeviceManagerCreate :: Ptr Display -> IO (Ptr ())

-- | Creates the @wl_data_device_manager@ global, which many clients expect.
dataDeviceManagerCreate :: (MonadIO m) => Ptr Display -> m (Ptr ())
dataDeviceManagerCreate a = liftIO (c_dataDeviceManagerCreate a)

foreign import ccall unsafe "hswlr_surface_commit"
  c_surfaceCommit :: Ptr Surface -> IO (Ptr Signal)

-- | Emitted when a commit has been applied.
surfaceCommit :: (MonadIO m) => Ptr Surface -> m (Ptr Signal)
surfaceCommit a = liftIO (c_surfaceCommit a)

foreign import ccall unsafe "hswlr_surface_map"
  c_surfaceMap :: Ptr Surface -> IO (Ptr Signal)

-- | Emitted when the surface is ready to be displayed.
surfaceMap :: (MonadIO m) => Ptr Surface -> m (Ptr Signal)
surfaceMap a = liftIO (c_surfaceMap a)

foreign import ccall unsafe "hswlr_surface_unmap"
  c_surfaceUnmap :: Ptr Surface -> IO (Ptr Signal)

-- | Emitted when the surface must no longer be displayed.
surfaceUnmap :: (MonadIO m) => Ptr Surface -> m (Ptr Signal)
surfaceUnmap a = liftIO (c_surfaceUnmap a)

foreign import ccall unsafe "hswlr_surface_destroy"
  c_surfaceDestroy :: Ptr Surface -> IO (Ptr Signal)

-- | Emitted when the surface is destroyed.
surfaceDestroy :: (MonadIO m) => Ptr Surface -> m (Ptr Signal)
surfaceDestroy a = liftIO (c_surfaceDestroy a)

foreign import ccall unsafe "hswlr_surface_mapped"
  c_surfaceMapped :: Ptr Surface -> IO CInt

surfaceMapped :: (MonadIO m) => Ptr Surface -> m Bool
surfaceMapped surface = liftIO $ (/= 0) <$> c_surfaceMapped surface

foreign import ccall unsafe "hswlr_surface_send_frame_done"
  c_surfaceSendFrameDone :: Ptr Surface -> IO ()

-- | Tells the client that it may draw the next frame.
surfaceSendFrameDone :: (MonadIO m) => Ptr Surface -> m ()
surfaceSendFrameDone a = liftIO (c_surfaceSendFrameDone a)

foreign import ccall unsafe "hswlr_surface_texture_size"
  c_surfaceTextureSize :: Ptr Surface -> Ptr Word32 -> Ptr Word32 -> IO CInt

-- | The size in pixels of the committed buffer, if there is one.
surfaceTextureSize :: (MonadIO m) => Ptr Surface -> m (Maybe (Int, Int))
surfaceTextureSize surface = liftIO $
  alloca $ \width -> alloca $ \height -> do
    found <- c_surfaceTextureSize surface width height
    if found == 0
      then pure Nothing
      else do
        w <- peek width
        h <- peek height
        pure (Just (fromIntegral w, fromIntegral h))

foreign import ccall unsafe "hswlr_surface_read_rgba"
  c_surfaceReadRgba :: Ptr Surface -> Ptr Word8 -> Word32 -> IO CInt

-- | Copies the pixels of the committed buffer as the bytes R, G, B, A, row after
-- row, with the given stride in bytes. The memory has to hold the height of
-- 'surfaceTextureSize' rows.
surfaceReadRgba :: (MonadIO m) => Ptr Surface -> Ptr Word8 -> Int -> m Bool
surfaceReadRgba surface destination stride =
  liftIO $
    (/= 0) <$> c_surfaceReadRgba surface destination (fromIntegral stride)
