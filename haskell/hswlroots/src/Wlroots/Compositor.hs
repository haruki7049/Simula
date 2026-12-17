{-# LANGUAGE ForeignFunctionInterface #-}

-- | The compositor global and the surfaces of the clients.
module Wlroots.Compositor
  ( Compositor,
    compositorCreate,
    compositorKeepBuffers,
    subcompositorCreate,
    viewporterCreate,
    dataDeviceManagerCreate,

    -- * Surfaces
    Surface,
    surfaceCommit,
    surfaceMap,
    surfaceUnmap,
    surfaceDestroy,
    surfaceMapped,
    surfaceMapBuffered,
    surfaceSendFrameDone,
    surfaceTextureSize,
    surfaceScale,
    surfaceSize,
    surfaceReadRgba,

    -- * Subsurfaces
    Subsurface,
    surfaceNewSubsurface,
    subsurfaceDestroy,
    subsurfaceSurface,
    subsurfacePosition,
    surfaceTree,
  )
where

import Control.Monad.IO.Class (MonadIO (..))
import Data.Word (Word32, Word8)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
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

foreign import ccall unsafe "hswlr_compositor_keep_buffers"
  c_compositorKeepBuffers :: Ptr Compositor -> IO CInt

-- | Keeps the latest buffer of every surface from the moment it is made, until the
-- compositor takes it with 'surfaceTakeKept'. Without a renderer, a buffer lives
-- only while the listeners of its commit run, and wlroots tells of a subsurface
-- after it has committed its first buffer: only a surface which is kept from the
-- start can show what it drew before it was heard of. Returns whether it worked.
compositorKeepBuffers :: (MonadIO m) => Ptr Compositor -> m Bool
compositorKeepBuffers compositor = liftIO $ (== 0) <$> c_compositorKeepBuffers compositor

foreign import ccall unsafe "wlr_subcompositor_create"
  c_subcompositorCreate :: Ptr Display -> IO (Ptr ())

-- | Creates the @wl_subcompositor@ global, for the clients which use subsurfaces.
subcompositorCreate :: (MonadIO m) => Ptr Display -> m (Ptr ())
subcompositorCreate a = liftIO (c_subcompositorCreate a)

foreign import ccall unsafe "wlr_viewporter_create"
  c_viewporterCreate :: Ptr Display -> IO (Ptr ())

-- | Creates the @wp_viewporter@ global. A client which has it can give a surface a size in
-- units which is not that of its buffer divided by the scale of the buffer, as a client which
-- draws with a GPU does for what it puts on a window. The size of a surface (see 'surfaceSize')
-- is what the clients mean by it from then on, and the surface texture has to be drawn into
-- that size.
viewporterCreate :: (MonadIO m) => Ptr Display -> m (Ptr ())
viewporterCreate a = liftIO (c_viewporterCreate a)

foreign import ccall unsafe "wlr_data_device_manager_create"
  c_dataDeviceManagerCreate :: Ptr Display -> IO (Ptr ())

-- | Creates the @wl_data_device_manager@ global, which many clients expect.
dataDeviceManagerCreate :: (MonadIO m) => Ptr Display -> m (Ptr ())
dataDeviceManagerCreate a = liftIO (c_dataDeviceManagerCreate a)

foreign import ccall unsafe "hswlr_surface_commit"
  c_surfaceCommit :: Ptr Surface -> IO (Ptr (Signal ()))

-- | Emitted when a commit has been applied.
surfaceCommit :: (MonadIO m) => Ptr Surface -> m (Ptr (Signal ()))
surfaceCommit a = liftIO (c_surfaceCommit a)

foreign import ccall unsafe "hswlr_surface_map"
  c_surfaceMap :: Ptr Surface -> IO (Ptr (Signal ()))

-- | Emitted when the surface is ready to be displayed.
surfaceMap :: (MonadIO m) => Ptr Surface -> m (Ptr (Signal ()))
surfaceMap a = liftIO (c_surfaceMap a)

foreign import ccall unsafe "hswlr_surface_unmap"
  c_surfaceUnmap :: Ptr Surface -> IO (Ptr (Signal ()))

-- | Emitted when the surface must no longer be displayed.
surfaceUnmap :: (MonadIO m) => Ptr Surface -> m (Ptr (Signal ()))
surfaceUnmap a = liftIO (c_surfaceUnmap a)

foreign import ccall unsafe "hswlr_surface_destroy"
  c_surfaceDestroy :: Ptr Surface -> IO (Ptr (Signal ()))

-- | Emitted when the surface is destroyed.
surfaceDestroy :: (MonadIO m) => Ptr Surface -> m (Ptr (Signal ()))
surfaceDestroy a = liftIO (c_surfaceDestroy a)

foreign import ccall unsafe "hswlr_surface_mapped"
  c_surfaceMapped :: Ptr Surface -> IO CInt

surfaceMapped :: (MonadIO m) => Ptr Surface -> m Bool
surfaceMapped surface = liftIO $ (/= 0) <$> c_surfaceMapped surface

-- Safe, because mapping emits the signal of the map, whose listeners are Haskell: a call which is
-- unsafe must not enter Haskell again (the RTS aborts, or hangs once a listener collects garbage).
foreign import ccall safe "hswlr_surface_map_buffered"
  c_surfaceMapBuffered :: Ptr Surface -> IO CInt

-- | Maps the surface if it has a buffer and is not mapped, which emits 'surfaceMap'. Returns whether it
-- did. A role of wlroots maps its surface on the commit which gives it a buffer; the role of an X11
-- window is given to the surface later than that commit may come, and maps it only on the next.
surfaceMapBuffered :: (MonadIO m) => Ptr Surface -> m Bool
surfaceMapBuffered surface = liftIO $ (/= 0) <$> c_surfaceMapBuffered surface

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

foreign import ccall unsafe "hswlr_surface_scale"
  c_surfaceScale :: Ptr Surface -> IO CInt

-- | The scale of the buffer of the latest commit (@wl_surface.set_buffer_scale@):
-- how many pixels of the buffer make one unit of the surface. A client which is
-- told nothing of a scale draws at 1.
surfaceScale :: (MonadIO m) => Ptr Surface -> m Int
surfaceScale surface = liftIO (fromIntegral <$> c_surfaceScale surface)

foreign import ccall unsafe "hswlr_surface_size"
  c_surfaceSize :: Ptr Surface -> Ptr CInt -> Ptr CInt -> IO ()

-- | The size of the surface in its own units as of the latest commit, which is the
-- size of its buffer divided by the scale of the buffer.
surfaceSize :: (MonadIO m) => Ptr Surface -> m (Int, Int)
surfaceSize surface = liftIO $
  alloca $ \width -> alloca $ \height -> do
    c_surfaceSize surface width height
    w <- peek width
    h <- peek height
    pure (fromIntegral w, fromIntegral h)

foreign import ccall unsafe "hswlr_surface_read_rgba"
  c_surfaceReadRgba :: Ptr Surface -> Ptr Word8 -> Word32 -> IO CInt

-- | Copies the pixels of the committed buffer as the bytes R, G, B, A, row after
-- row, with the given stride in bytes. The memory has to hold the height of
-- 'surfaceTextureSize' rows.
surfaceReadRgba :: (MonadIO m) => Ptr Surface -> Ptr Word8 -> Int -> m Bool
surfaceReadRgba surface destination stride =
  liftIO $
    (/= 0) <$> c_surfaceReadRgba surface destination (fromIntegral stride)

-- Subsurfaces -------------------------------------------------------------------

-- | @struct wlr_subsurface@, a surface which a client puts on another one, to
-- draw a part of its window on its own.
data Subsurface

foreign import ccall unsafe "hswlr_surface_new_subsurface"
  c_surfaceNewSubsurface :: Ptr Surface -> IO (Ptr (Signal Subsurface))

-- | Emitted with a 'Subsurface' when a subsurface is added to the surface.
surfaceNewSubsurface :: (MonadIO m) => Ptr Surface -> m (Ptr (Signal Subsurface))
surfaceNewSubsurface a = liftIO (c_surfaceNewSubsurface a)

foreign import ccall unsafe "hswlr_subsurface_destroy"
  c_subsurfaceDestroy :: Ptr Subsurface -> IO (Ptr (Signal ()))

-- | Emitted when the subsurface is destroyed. Remove every listener on it, and on
-- its surface, by then.
subsurfaceDestroy :: (MonadIO m) => Ptr Subsurface -> m (Ptr (Signal ()))
subsurfaceDestroy a = liftIO (c_subsurfaceDestroy a)

foreign import ccall unsafe "hswlr_subsurface_surface"
  c_subsurfaceSurface :: Ptr Subsurface -> IO (Ptr Surface)

subsurfaceSurface :: (MonadIO m) => Ptr Subsurface -> m (Ptr Surface)
subsurfaceSurface a = liftIO (c_subsurfaceSurface a)

foreign import ccall unsafe "hswlr_subsurface_position"
  c_subsurfacePosition :: Ptr Subsurface -> Ptr CInt -> Ptr CInt -> IO ()

-- | Where the subsurface is, in the coordinates of its parent surface.
subsurfacePosition :: (MonadIO m) => Ptr Subsurface -> m (Int, Int)
subsurfacePosition subsurface = liftIO $ alloca $ \x -> alloca $ \y -> do
  c_subsurfacePosition subsurface x y
  px <- peek x
  py <- peek y
  pure (fromIntegral px, fromIntegral py)

foreign import ccall unsafe "hswlr_surface_tree_count"
  c_surfaceTreeCount :: Ptr Surface -> IO CSize

foreign import ccall unsafe "hswlr_surface_tree_fill"
  c_surfaceTreeFill :: Ptr Surface -> Ptr (Ptr Surface) -> Ptr CInt -> Ptr CInt -> CSize -> IO CSize

-- | The mapped surfaces of the tree of a surface, which is the surface itself and
-- its subsurfaces, from the root to the leaves, which is the order to draw them
-- in. Each comes with its position relative to the root surface.
surfaceTree :: (MonadIO m) => Ptr Surface -> m [(Ptr Surface, Int, Int)]
surfaceTree surface = liftIO $ do
  count <- fromIntegral <$> c_surfaceTreeCount surface
  allocaArray count $ \surfaces -> allocaArray count $ \xs -> allocaArray count $ \ys -> do
    found <- fromIntegral <$> c_surfaceTreeFill surface surfaces xs ys (fromIntegral count)
    let n = min count found
    zip3 <$> peekArray n surfaces <*> (map fromIntegral <$> peekArray n xs) <*> (map fromIntegral <$> peekArray n ys)
