{-# LANGUAGE CApiFFI #-}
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

#include <wlr/types/wlr_layer_shell_v1.h>

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bits ((.&.))
import Data.Word (Word32)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CBool (..), CInt (..))
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff)
import Wlroots.Compositor (Surface)
import Wlroots.Wayland (Display, Signal)
import Wlroots.XdgShell (Popup)

-- | @struct wlr_layer_shell_v1@
data LayerShell

-- | @struct wlr_layer_surface_v1@
data LayerSurface

foreign import capi unsafe "wlr/types/wlr_layer_shell_v1.h wlr_layer_shell_v1_create"
  c_layerShellCreate :: Ptr Display -> Word32 -> IO (Ptr LayerShell)

-- | Creates the @zwlr_layer_shell_v1@ global.
layerShellCreate :: (MonadIO m) => Ptr Display -> Word32 -> m (Ptr LayerShell)
layerShellCreate a b = liftIO (c_layerShellCreate a b)

-- | Emitted with a 'LayerSurface' when a client makes one. It is not mapped yet, and
-- has to be configured once it has made its first commit.
layerShellNewSurface :: (MonadIO m) => Ptr LayerShell -> m (Ptr (Signal LayerSurface))
layerShellNewSurface shell = pure (shell `plusPtr` #{offset struct wlr_layer_shell_v1, events.new_surface})

layerSurfaceSurface :: (MonadIO m) => Ptr LayerSurface -> m (Ptr Surface)
layerSurfaceSurface layer = liftIO (peekByteOff layer #{offset struct wlr_layer_surface_v1, surface})

-- | Emitted when the surface is destroyed. Remove every listener on it, and on its
-- surface, by then.
layerSurfaceDestroy :: (MonadIO m) => Ptr LayerSurface -> m (Ptr (Signal ()))
layerSurfaceDestroy layer = pure (layer `plusPtr` #{offset struct wlr_layer_surface_v1, events.destroy})

-- | Emitted with a 'Popup' when the surface gets one, a menu of a bar for instance.
layerSurfaceNewPopup :: (MonadIO m) => Ptr LayerSurface -> m (Ptr (Signal Popup))
layerSurfaceNewPopup layer = pure (layer `plusPtr` #{offset struct wlr_layer_surface_v1, events.new_popup})

-- | Whether the commit being handled is the first one of the surface, which the
-- compositor has to answer with 'layerSurfaceConfigure'.
layerSurfaceInitialCommit :: (MonadIO m) => Ptr LayerSurface -> m Bool
layerSurfaceInitialCommit layer = liftIO $ (/= 0) <$> (peekByteOff layer #{offset struct wlr_layer_surface_v1, initial_commit} :: IO CBool)

-- | The size which the client asks for. 0 in a direction means as much as there is,
-- which a client which is anchored to both edges of that direction asks for.
layerSurfaceDesiredSize :: (MonadIO m) => Ptr LayerSurface -> m (Int, Int)
layerSurfaceDesiredSize layer = liftIO $ do
  w <- peekByteOff layer #{offset struct wlr_layer_surface_v1, current.desired_width} :: IO Word32
  h <- peekByteOff layer #{offset struct wlr_layer_surface_v1, current.desired_height} :: IO Word32
  pure (fromIntegral w, fromIntegral h)

-- | Whether the commit being handled has changed the size which the client asks for.
layerSurfaceSizeChanged :: (MonadIO m) => Ptr LayerSurface -> m Bool
layerSurfaceSizeChanged layer = liftIO $ do
  committed <- peekByteOff layer #{offset struct wlr_layer_surface_v1, current.committed} :: IO Word32
  pure (committed .&. #{const WLR_LAYER_SURFACE_V1_STATE_DESIRED_SIZE} /= 0)

-- | An edge of the screen which a surface may be anchored to.
data Edge = EdgeTop | EdgeBottom | EdgeLeft | EdgeRight
  deriving (Eq, Show)

-- | The edges which the client anchors the surface to.
layerSurfaceAnchors :: (MonadIO m) => Ptr LayerSurface -> m [Edge]
layerSurfaceAnchors layer = liftIO $ do
  anchor <- peekByteOff layer #{offset struct wlr_layer_surface_v1, current.anchor} :: IO Word32
  pure [edge | (bit, edge) <- [(1, EdgeTop), (2, EdgeBottom), (4, EdgeLeft), (8, EdgeRight)], anchor .&. bit /= 0]

-- | The layer a surface asks to be in, from the farthest to the nearest.
data Layer = Background | Bottom | Top | Overlay
  deriving (Eq, Show)

layerSurfaceLayer :: (MonadIO m) => Ptr LayerSurface -> m Layer
layerSurfaceLayer layer = liftIO $ do
  value <- peekByteOff layer #{offset struct wlr_layer_surface_v1, current.layer} :: IO CInt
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

layerSurfaceKeyboardInteractivity :: (MonadIO m) => Ptr LayerSurface -> m KeyboardInteractivity
layerSurfaceKeyboardInteractivity layer = liftIO $ do
  value <- peekByteOff layer #{offset struct wlr_layer_surface_v1, current.keyboard_interactive} :: IO CInt
  pure $ case value of
    1 -> ExclusiveKeyboard
    2 -> KeyboardOnDemand
    _ -> NoKeyboard

foreign import capi unsafe "wlr/types/wlr_layer_shell_v1.h wlr_layer_surface_v1_configure"
  c_layerSurfaceConfigure :: Ptr LayerSurface -> Word32 -> Word32 -> IO Word32

-- | Tells the client how large its surface is. The surface is shown once the client
-- has drawn it at that size.
layerSurfaceConfigure :: (MonadIO m) => Ptr LayerSurface -> Int -> Int -> m ()
layerSurfaceConfigure layer width height =
  liftIO $ void (c_layerSurfaceConfigure layer (fromIntegral width) (fromIntegral height))

-- Safe: the destruction of the surface emits signals, which Haskell listeners hear.
foreign import capi safe "wlr/types/wlr_layer_shell_v1.h wlr_layer_surface_v1_destroy"
  c_layerSurfaceClose :: Ptr LayerSurface -> IO ()

-- | Tells the client that its surface is closed, and destroys it.
layerSurfaceClose :: (MonadIO m) => Ptr LayerSurface -> m ()
layerSurfaceClose a = liftIO (c_layerSurfaceClose a)

-- | The name which the client gives the purpose of the surface, such as @launcher@.
layerSurfaceNamespace :: (MonadIO m) => Ptr LayerSurface -> m (Maybe String)
layerSurfaceNamespace layer = liftIO $ do
  name <- peekByteOff layer #{offset struct wlr_layer_surface_v1, namespace} :: IO CString
  if name == nullPtr then pure Nothing else Just <$> peekCString name
