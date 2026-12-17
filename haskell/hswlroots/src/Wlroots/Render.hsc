{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | The renderer of wlroots. A compositor which never draws on an output only
-- needs one to make textures out of the buffers of its clients.
module Wlroots.Render
  ( Renderer,
    pixmanRendererCreate,
    rendererInitWlDisplay,
    rendererDestroy,
  )
where

#include <wlr/render/pixman.h>
#include <wlr/render/wlr_renderer.h>

import Control.Monad.IO.Class (MonadIO (..))
import Foreign.C.Types (CBool (..))
import Foreign.Ptr (Ptr)
import Wlroots.Wayland (Display)

-- | @struct wlr_renderer@
data Renderer

foreign import capi unsafe "wlr/render/pixman.h wlr_pixman_renderer_create"
  c_pixmanRendererCreate :: IO (Ptr Renderer)

-- | A renderer which draws with the CPU, so that no GPU is needed.
pixmanRendererCreate :: (MonadIO m) => m (Ptr Renderer)
pixmanRendererCreate = liftIO c_pixmanRendererCreate

foreign import ccall unsafe "wlr_renderer_init_wl_display"
  c_rendererInitWlDisplay :: Ptr Renderer -> Ptr Display -> IO CBool

-- | Makes the globals which the renderer supports, such as @wl_shm@, available
-- to the clients of the display.
rendererInitWlDisplay :: (MonadIO m) => Ptr Renderer -> Ptr Display -> m Bool
rendererInitWlDisplay renderer display = liftIO $ (/= 0) <$> c_rendererInitWlDisplay renderer display

foreign import ccall safe "wlr_renderer_destroy"
  c_rendererDestroy :: Ptr Renderer -> IO ()

-- | Destroy it after the display.
rendererDestroy :: (MonadIO m) => Ptr Renderer -> m ()
rendererDestroy a = liftIO (c_rendererDestroy a)
