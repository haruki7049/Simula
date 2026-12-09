{-# LANGUAGE ForeignFunctionInterface #-}

-- | The @wlr-layer-shell@ protocol, through which clients get surfaces which are
-- not windows: launchers, bars, notifications and the like. They ask for a layer,
-- an edge of the screen, a size and the keyboard.
module Wlroots.LayerShell
  ( LayerShell,
    layerShellCreate,
    layerShellNewSurface,
    LayerSurface,
    layerSurfaceSurface,
    layerSurfaceDestroy,
    layerSurfaceNewPopup,
    layerSurfaceInitialCommit,
    layerSurfaceDesiredSize,
    layerSurfaceSizeChanged,
    Edge (..),
    layerSurfaceAnchors,
    Layer (..),
    layerSurfaceLayer,
    KeyboardInteractivity (..),
    layerSurfaceKeyboardInteractivity,
    layerSurfaceConfigure,
    layerSurfaceClose,
    layerSurfaceNamespace,
  )
where

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bits ((.&.))
import Data.Word (Word32)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Wlroots.Compositor (Surface)
import Wlroots.Wayland (Display, Signal)
import Wlroots.XdgShell (Popup)

-- | @struct wlr_layer_shell_v1@
data LayerShell

-- | @struct wlr_layer_surface_v1@
data LayerSurface

foreign import ccall unsafe "hswlr_layer_shell_create"
  c_layerShellCreate :: Ptr Display -> Word32 -> IO (Ptr LayerShell)

-- | Creates the @zwlr_layer_shell_v1@ global.
layerShellCreate :: (MonadIO m) => Ptr Display -> Word32 -> m (Ptr LayerShell)
layerShellCreate a b = liftIO (c_layerShellCreate a b)

foreign import ccall unsafe "hswlr_layer_shell_new_surface"
  c_layerShellNewSurface :: Ptr LayerShell -> IO (Ptr (Signal LayerSurface))

-- | Emitted with a 'LayerSurface' when a client makes one. It is not mapped yet, and
-- has to be configured once it has made its first commit.
layerShellNewSurface :: (MonadIO m) => Ptr LayerShell -> m (Ptr (Signal LayerSurface))
layerShellNewSurface a = liftIO (c_layerShellNewSurface a)

foreign import ccall unsafe "hswlr_layer_surface_surface"
  c_layerSurfaceSurface :: Ptr LayerSurface -> IO (Ptr Surface)

layerSurfaceSurface :: (MonadIO m) => Ptr LayerSurface -> m (Ptr Surface)
layerSurfaceSurface a = liftIO (c_layerSurfaceSurface a)

foreign import ccall unsafe "hswlr_layer_surface_destroy"
  c_layerSurfaceDestroy :: Ptr LayerSurface -> IO (Ptr (Signal ()))

-- | Emitted when the surface is destroyed. Remove every listener on it, and on its
-- surface, by then.
layerSurfaceDestroy :: (MonadIO m) => Ptr LayerSurface -> m (Ptr (Signal ()))
layerSurfaceDestroy a = liftIO (c_layerSurfaceDestroy a)

foreign import ccall unsafe "hswlr_layer_surface_new_popup"
  c_layerSurfaceNewPopup :: Ptr LayerSurface -> IO (Ptr (Signal Popup))

-- | Emitted with a 'Popup' when the surface gets one, a menu of a bar for instance.
layerSurfaceNewPopup :: (MonadIO m) => Ptr LayerSurface -> m (Ptr (Signal Popup))
layerSurfaceNewPopup a = liftIO (c_layerSurfaceNewPopup a)

foreign import ccall unsafe "hswlr_layer_surface_initial_commit"
  c_layerSurfaceInitialCommit :: Ptr LayerSurface -> IO CInt

-- | Whether the commit being handled is the first one of the surface, which the
-- compositor has to answer with 'layerSurfaceConfigure'.
layerSurfaceInitialCommit :: (MonadIO m) => Ptr LayerSurface -> m Bool
layerSurfaceInitialCommit layer = liftIO $ (/= 0) <$> c_layerSurfaceInitialCommit layer

foreign import ccall unsafe "hswlr_layer_surface_desired_size"
  c_layerSurfaceDesiredSize :: Ptr LayerSurface -> Ptr Word32 -> Ptr Word32 -> IO ()

-- | The size which the client asks for. 0 in a direction means as much as there is,
-- which a client which is anchored to both edges of that direction asks for.
layerSurfaceDesiredSize :: (MonadIO m) => Ptr LayerSurface -> m (Int, Int)
layerSurfaceDesiredSize layer = liftIO $ alloca $ \width -> alloca $ \height -> do
  c_layerSurfaceDesiredSize layer width height
  w <- peek width
  h <- peek height
  pure (fromIntegral w, fromIntegral h)

foreign import ccall unsafe "hswlr_layer_surface_size_changed"
  c_layerSurfaceSizeChanged :: Ptr LayerSurface -> IO CInt

-- | Whether the commit being handled has changed the size which the client asks for.
layerSurfaceSizeChanged :: (MonadIO m) => Ptr LayerSurface -> m Bool
layerSurfaceSizeChanged layer = liftIO $ (/= 0) <$> c_layerSurfaceSizeChanged layer

-- | An edge of the screen which a surface may be anchored to.
data Edge = EdgeTop | EdgeBottom | EdgeLeft | EdgeRight
  deriving (Eq, Show)

foreign import ccall unsafe "hswlr_layer_surface_anchor"
  c_layerSurfaceAnchor :: Ptr LayerSurface -> IO Word32

-- | The edges which the client anchors the surface to.
layerSurfaceAnchors :: (MonadIO m) => Ptr LayerSurface -> m [Edge]
layerSurfaceAnchors layer = liftIO $ do
  anchor <- c_layerSurfaceAnchor layer
  pure [edge | (bit, edge) <- [(1, EdgeTop), (2, EdgeBottom), (4, EdgeLeft), (8, EdgeRight)], anchor .&. bit /= 0]

-- | The layer a surface asks to be in, from the farthest to the nearest.
data Layer = Background | Bottom | Top | Overlay
  deriving (Eq, Show)

foreign import ccall unsafe "hswlr_layer_surface_layer"
  c_layerSurfaceLayer :: Ptr LayerSurface -> IO CInt

layerSurfaceLayer :: (MonadIO m) => Ptr LayerSurface -> m Layer
layerSurfaceLayer layer = liftIO $ do
  value <- c_layerSurfaceLayer layer
  pure $ case value of
    0 -> Background
    1 -> Bottom
    3 -> Overlay
    _ -> Top

-- | Whether the surface wants the keyboard.
data KeyboardInteractivity
  = -- | Never
    NoKeyboard
  | -- | Always, and no other surface is to have it
    ExclusiveKeyboard
  | -- | When it is given the focus, by a click for instance
    KeyboardOnDemand
  deriving (Eq, Show)

foreign import ccall unsafe "hswlr_layer_surface_keyboard_interactivity"
  c_layerSurfaceKeyboardInteractivity :: Ptr LayerSurface -> IO CInt

layerSurfaceKeyboardInteractivity :: (MonadIO m) => Ptr LayerSurface -> m KeyboardInteractivity
layerSurfaceKeyboardInteractivity layer = liftIO $ do
  value <- c_layerSurfaceKeyboardInteractivity layer
  pure $ case value of
    1 -> ExclusiveKeyboard
    2 -> KeyboardOnDemand
    _ -> NoKeyboard

foreign import ccall unsafe "hswlr_layer_surface_configure"
  c_layerSurfaceConfigure :: Ptr LayerSurface -> Word32 -> Word32 -> IO Word32

-- | Tells the client how large its surface is. The surface is shown once the client
-- has drawn it at that size.
layerSurfaceConfigure :: (MonadIO m) => Ptr LayerSurface -> Int -> Int -> m ()
layerSurfaceConfigure layer width height =
  liftIO $ void (c_layerSurfaceConfigure layer (fromIntegral width) (fromIntegral height))

-- Safe: the destruction of the surface emits signals, which Haskell listeners hear.
foreign import ccall safe "hswlr_layer_surface_close"
  c_layerSurfaceClose :: Ptr LayerSurface -> IO ()

-- | Tells the client that its surface is closed, and destroys it.
layerSurfaceClose :: (MonadIO m) => Ptr LayerSurface -> m ()
layerSurfaceClose a = liftIO (c_layerSurfaceClose a)

foreign import ccall unsafe "hswlr_layer_surface_namespace"
  c_layerSurfaceNamespace :: Ptr LayerSurface -> IO CString

-- | The name which the client gives the purpose of the surface, such as @launcher@.
layerSurfaceNamespace :: (MonadIO m) => Ptr LayerSurface -> m (Maybe String)
layerSurfaceNamespace layer = liftIO $ do
  name <- c_layerSurfaceNamespace layer
  if name == nullPtr then pure Nothing else Just <$> peekCString name
