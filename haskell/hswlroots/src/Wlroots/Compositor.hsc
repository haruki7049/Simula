{-# LANGUAGE CApiFFI #-}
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
    surfacePointAcceptsInput,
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

#include <time.h>
#include <wlr/render/wlr_texture.h>
#include <wlr/types/wlr_compositor.h>
#include <wlr/types/wlr_subcompositor.h>

import Control.Monad.IO.Class (MonadIO (..))
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Word (Word32, Word8)
import Foreign.C.Types (CBool (..), CDouble (..), CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (FunPtr, Ptr, castPtr, nullPtr, plusPtr)
import Foreign.StablePtr (castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import System.IO.Unsafe (unsafePerformIO)
import Wlroots.Internal (guarded)
import Wlroots.Keeper (keepBuffers)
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

-- | Keeps the latest buffer of every surface from the moment it is made, until the
-- compositor takes it with 'surfaceTakeKept'. Without a renderer, a buffer lives
-- only while the listeners of its commit run, and wlroots tells of a subsurface
-- after it has committed its first buffer: only a surface which is kept from the
-- start can show what it drew before it was heard of. Returns whether it worked.
compositorKeepBuffers :: (MonadIO m) => Ptr Compositor -> m Bool
compositorKeepBuffers compositor = liftIO (keepBuffers (castPtr compositor))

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

-- | Emitted when a commit has been applied.
surfaceCommit :: (MonadIO m) => Ptr Surface -> m (Ptr (Signal ()))
surfaceCommit surface = pure (surface `plusPtr` #{offset struct wlr_surface, events.commit})

-- | Emitted when the surface is ready to be displayed.
surfaceMap :: (MonadIO m) => Ptr Surface -> m (Ptr (Signal ()))
surfaceMap surface = pure (surface `plusPtr` #{offset struct wlr_surface, events.map})

-- | Emitted when the surface must no longer be displayed.
surfaceUnmap :: (MonadIO m) => Ptr Surface -> m (Ptr (Signal ()))
surfaceUnmap surface = pure (surface `plusPtr` #{offset struct wlr_surface, events.unmap})

-- | Emitted when the surface is destroyed.
surfaceDestroy :: (MonadIO m) => Ptr Surface -> m (Ptr (Signal ()))
surfaceDestroy surface = pure (surface `plusPtr` #{offset struct wlr_surface, events.destroy})

surfaceMapped :: (MonadIO m) => Ptr Surface -> m Bool
surfaceMapped surface = liftIO $ (/= 0) <$> (peekByteOff surface #{offset struct wlr_surface, mapped} :: IO CBool)

foreign import capi unsafe "wlr/types/wlr_compositor.h wlr_surface_has_buffer"
  c_surfaceHasBuffer :: Ptr Surface -> IO CBool

-- Safe, because mapping emits the signal of the map, whose listeners are Haskell: a call which is
-- unsafe must not enter Haskell again (the RTS aborts, or hangs once a listener collects garbage).
foreign import capi safe "wlr/types/wlr_compositor.h wlr_surface_map"
  c_surfaceMap :: Ptr Surface -> IO ()

-- | Maps the surface if it has a buffer and is not mapped, which emits 'surfaceMap'. Returns whether it
-- did. A role of wlroots maps its surface on the commit which gives it a buffer; the role of an X11
-- window is given to the surface later than that commit may come, and maps it only on the next.
-- Xwayland maps a surface only on a commit after the window is associated with it, so a window
-- whose client committed first and has nothing more to draw (a message box) would stay unmapped.
surfaceMapBuffered :: (MonadIO m) => Ptr Surface -> m Bool
surfaceMapBuffered surface = liftIO $ do
  mapped <- surfaceMapped surface
  hasBuffer <- (/= 0) <$> c_surfaceHasBuffer surface
  if mapped || not hasBuffer
    then pure False
    else c_surfaceMap surface >> pure True

foreign import capi unsafe "time.h clock_gettime"
  c_clockGettime :: CInt -> Ptr () -> IO CInt

-- Safe: it answers the frame callbacks of the client, which destroys their resources.
foreign import capi safe "wlr/types/wlr_compositor.h wlr_surface_send_frame_done"
  c_surfaceSendFrameDone :: Ptr Surface -> Ptr () -> IO ()

-- | Tells the client that it may draw the next frame.
surfaceSendFrameDone :: (MonadIO m) => Ptr Surface -> m ()
surfaceSendFrameDone surface = liftIO $
  allocaBytes #{size struct timespec} $ \now -> do
    _ <- c_clockGettime #{const CLOCK_MONOTONIC} now
    c_surfaceSendFrameDone surface now

foreign import capi unsafe "wlr/types/wlr_compositor.h wlr_surface_get_texture"
  c_surfaceGetTexture :: Ptr Surface -> IO (Ptr ())

-- | The size in pixels of the committed buffer, if there is one.
surfaceTextureSize :: (MonadIO m) => Ptr Surface -> m (Maybe (Int, Int))
surfaceTextureSize surface = liftIO $ do
  texture <- c_surfaceGetTexture surface
  if texture == nullPtr
    then pure Nothing
    else do
      width <- peekByteOff texture #{offset struct wlr_texture, width} :: IO Word32
      height <- peekByteOff texture #{offset struct wlr_texture, height} :: IO Word32
      pure (Just (fromIntegral width, fromIntegral height))

-- | The scale of the buffer of the latest commit (@wl_surface.set_buffer_scale@):
-- how many pixels of the buffer make one unit of the surface. A client which is
-- told nothing of a scale draws at 1.
surfaceScale :: (MonadIO m) => Ptr Surface -> m Int
surfaceScale surface = liftIO $ fromIntegral <$> (peekByteOff surface #{offset struct wlr_surface, current.scale} :: IO CInt)

-- | The size of the surface in its own units as of the latest commit, which is the
-- size of its buffer divided by the scale of the buffer.
surfaceSize :: (MonadIO m) => Ptr Surface -> m (Int, Int)
surfaceSize surface = liftIO $ do
  width <- peekByteOff surface #{offset struct wlr_surface, current.width} :: IO CInt
  height <- peekByteOff surface #{offset struct wlr_surface, current.height} :: IO CInt
  pure (fromIntegral width, fromIntegral height)

foreign import capi unsafe "wlr/types/wlr_compositor.h wlr_surface_point_accepts_input"
  c_surfacePointAcceptsInput :: Ptr Surface -> CDouble -> CDouble -> IO CBool

-- | Whether the surface takes input at the point, given in its own units from its top left corner:
-- what the client set with @wl_surface.set_input_region@, inside the surface. A client which draws
-- with a subsurface of its own (Firefox does) leaves that one with no input at all, so that the
-- window below it takes it. The subsurfaces of the surface are not looked at.
surfacePointAcceptsInput :: (MonadIO m) => Ptr Surface -> Double -> Double -> m Bool
surfacePointAcceptsInput surface x y = liftIO $ (/= 0) <$> c_surfacePointAcceptsInput surface (realToFrac x) (realToFrac y)

-- Safe for the same reason as every call which reads from a renderer: it can reach a listener
-- through the destruction of a buffer.
foreign import capi safe "wlr/render/wlr_texture.h wlr_texture_read_pixels"
  c_textureReadPixels :: Ptr () -> Ptr () -> IO CBool

-- | Copies the pixels of the committed buffer as the bytes R, G, B, A, row after
-- row, with the given stride in bytes. The memory has to hold the height of
-- 'surfaceTextureSize' rows.
surfaceReadRgba :: (MonadIO m) => Ptr Surface -> Ptr Word8 -> Int -> m Bool
surfaceReadRgba surface destination stride = liftIO $ do
  texture <- c_surfaceGetTexture surface
  if texture == nullPtr
    then pure False
    else allocaBytes #{size struct wlr_texture_read_pixels_options} $ \options -> do
      fillBytes options 0 #{size struct wlr_texture_read_pixels_options}
      pokeByteOff options #{offset struct wlr_texture_read_pixels_options, data} destination
      -- DRM_FORMAT_ABGR8888, which is the bytes R, G, B, A in memory
      pokeByteOff options #{offset struct wlr_texture_read_pixels_options, format} (0x34324241 :: Word32)
      pokeByteOff options #{offset struct wlr_texture_read_pixels_options, stride} (fromIntegral stride :: Word32)
      (/= 0) <$> c_textureReadPixels texture options

-- Subsurfaces -------------------------------------------------------------------

-- | @struct wlr_subsurface@, a surface which a client puts on another one, to
-- draw a part of its window on its own.
data Subsurface

-- | Emitted with a 'Subsurface' when a subsurface is added to the surface.
surfaceNewSubsurface :: (MonadIO m) => Ptr Surface -> m (Ptr (Signal Subsurface))
surfaceNewSubsurface surface = pure (surface `plusPtr` #{offset struct wlr_surface, events.new_subsurface})

-- | Emitted when the subsurface is destroyed. Remove every listener on it, and on
-- its surface, by then.
subsurfaceDestroy :: (MonadIO m) => Ptr Subsurface -> m (Ptr (Signal ()))
subsurfaceDestroy subsurface = pure (subsurface `plusPtr` #{offset struct wlr_subsurface, events.destroy})

subsurfaceSurface :: (MonadIO m) => Ptr Subsurface -> m (Ptr Surface)
subsurfaceSurface subsurface = liftIO (peekByteOff subsurface #{offset struct wlr_subsurface, surface})

-- | Where the subsurface is, in the coordinates of its parent surface.
subsurfacePosition :: (MonadIO m) => Ptr Subsurface -> m (Int, Int)
subsurfacePosition subsurface = liftIO $ do
  x <- peekByteOff subsurface #{offset struct wlr_subsurface, current.x} :: IO CInt
  y <- peekByteOff subsurface #{offset struct wlr_subsurface, current.y} :: IO CInt
  pure (fromIntegral x, fromIntegral y)

-- | @wlr_surface_iterator_func_t@
type Visit = Ptr Surface -> CInt -> CInt -> Ptr () -> IO ()

foreign import ccall "wrapper"
  wrapVisit :: Visit -> IO (FunPtr Visit)

-- Safe: the iterator is Haskell.
foreign import capi safe "wlr/types/wlr_compositor.h wlr_surface_for_each_surface"
  c_surfaceForEachSurface :: Ptr Surface -> FunPtr Visit -> Ptr () -> IO ()

-- | Adds what it is given to the list which the pointer (a stable pointer to a reference) names.
-- Made once, and never freed.
{-# NOINLINE visit #-}
visit :: FunPtr Visit
visit = unsafePerformIO $ wrapVisit $ \surface x y collected -> guarded "surface tree" () $ do
  found <- deRefStablePtr (castPtrToStablePtr collected) :: IO (IORef [(Ptr Surface, Int, Int)])
  atomicModifyIORef' found (\old -> ((surface, fromIntegral x, fromIntegral y) : old, ()))

-- | The mapped surfaces of the tree of a surface, which is the surface itself and
-- its subsurfaces, from the root to the leaves, which is the order to draw them
-- in. Each comes with its position relative to the root surface.
surfaceTree :: (MonadIO m) => Ptr Surface -> m [(Ptr Surface, Int, Int)]
surfaceTree surface = liftIO $ do
  found <- newIORef []
  stable <- newStablePtr found
  c_surfaceForEachSurface surface visit (castStablePtrToPtr stable)
  freeStablePtr stable
  reverse <$> readIORef found
