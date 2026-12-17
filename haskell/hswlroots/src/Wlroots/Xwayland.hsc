{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Xwayland: wlroots starts the X server, which is a client of the compositor,
-- and is the window manager (XWM) of its windows. A window of an X11 client comes
-- as an 'XwaylandSurface'; once it is associated with a Wayland surface (see
-- 'xwaylandSurfaceAssociate'), that surface is shown like any other.
module Wlroots.Xwayland
  ( Xwayland,
    xwaylandCreate,
    xwaylandDestroy,
    xwaylandSetSeat,
    xwaylandDisplayName,
    xwaylandNewSurface,
    xwaylandReady,

    -- * Surfaces
    XwaylandSurface,
    xwaylandSurfaceDestroy,
    xwaylandSurfaceAssociate,
    xwaylandSurfaceDissociate,
    xwaylandSurfaceRequestConfigure,
    xwaylandSurfaceSetOverrideRedirect,
    xwaylandSurfaceSurface,
    xwaylandSurfaceOverrideRedirect,
    xwaylandSurfaceIsPopup,
    xwaylandSurfaceWantsFocus,
    xwaylandSurfaceGeometry,
    xwaylandSurfaceParent,
    xwaylandSurfaceTitle,
    xwaylandSurfaceClass,
    xwaylandSurfaceConfigure,
    xwaylandSurfaceActivate,
    xwaylandSurfaceOfferFocus,
    xwaylandSurfaceClose,
    ConfigureRequest (..),
    configureRequest,
  )
where

#include <wlr/xwayland.h>

import Control.Monad.IO.Class (MonadIO (..))
import Data.Int (Int16)
import Data.Word (Word16)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CBool (..), CInt (..))
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff)
import Wlroots.Compositor (Compositor, Surface)
import Wlroots.Seat (Seat)
import Wlroots.Wayland (Display, Signal)

-- | @struct wlr_xwayland@
data Xwayland

-- | @struct wlr_xwayland_surface@, a window of an X11 client
data XwaylandSurface

-- Safe: the X server may be started at once, and its window manager emits signals.
foreign import capi safe "wlr/xwayland/xwayland.h wlr_xwayland_create"
  c_xwaylandCreate :: Ptr Display -> Ptr Compositor -> CBool -> IO (Ptr Xwayland)

-- | Creates the X server and the window manager. Lazy, the X server is started
-- only when an X11 client connects to its socket, which is opened at once. Nothing
-- if the sockets could not be opened.
xwaylandCreate :: (MonadIO m) => Ptr Display -> Ptr Compositor -> Bool -> m (Maybe (Ptr Xwayland))
xwaylandCreate display compositor lazy = liftIO $ do
  found <- c_xwaylandCreate display compositor (if lazy then 1 else 0)
  pure (if found == nullPtr then Nothing else Just found)

-- Safe: it destroys the windows, whose signals Haskell listeners hear.
foreign import ccall safe "wlr_xwayland_destroy"
  c_xwaylandDestroy :: Ptr Xwayland -> IO ()

-- | Stops the X server, and destroys its windows.
xwaylandDestroy :: (MonadIO m) => Ptr Xwayland -> m ()
xwaylandDestroy a = liftIO (c_xwaylandDestroy a)

-- Safe: it makes the window manager take the selection of the seat, which emits signals.
foreign import capi safe "wlr/xwayland/xwayland.h wlr_xwayland_set_seat"
  c_xwaylandSetSeat :: Ptr Xwayland -> Ptr Seat -> IO ()

-- | Lets the X clients have the keyboard focus and the selection of the seat.
xwaylandSetSeat :: (MonadIO m) => Ptr Xwayland -> Ptr Seat -> m ()
xwaylandSetSeat a b = liftIO (c_xwaylandSetSeat a b)

-- | What @DISPLAY@ is to be for the clients which are to use the X server, like @:0@.
xwaylandDisplayName :: (MonadIO m) => Ptr Xwayland -> m (Maybe String)
xwaylandDisplayName xwayland = liftIO $ do
  name <- peekByteOff xwayland #{offset struct wlr_xwayland, display_name} :: IO CString
  if name == nullPtr then pure Nothing else Just <$> peekCString name

-- | Emitted with an 'XwaylandSurface' when an X11 client creates a window. It has
-- no Wayland surface until 'xwaylandSurfaceAssociate'.
xwaylandNewSurface :: (MonadIO m) => Ptr Xwayland -> m (Ptr (Signal XwaylandSurface))
xwaylandNewSurface xwayland = pure (xwayland `plusPtr` #{offset struct wlr_xwayland, events.new_surface})

-- | Emitted when the X server is running and the window manager has started.
xwaylandReady :: (MonadIO m) => Ptr Xwayland -> m (Ptr (Signal ()))
xwaylandReady xwayland = pure (xwayland `plusPtr` #{offset struct wlr_xwayland, events.ready})

-- Surfaces ---------------------------------------------------------------------

-- | Emitted when the window is destroyed. Remove every listener on it by then.
xwaylandSurfaceDestroy :: (MonadIO m) => Ptr XwaylandSurface -> m (Ptr (Signal ()))
xwaylandSurfaceDestroy xsurface = pure (xsurface `plusPtr` #{offset struct wlr_xwayland_surface, events.destroy})

-- | Emitted when the window gets its Wayland surface ('xwaylandSurfaceSurface').
xwaylandSurfaceAssociate :: (MonadIO m) => Ptr XwaylandSurface -> m (Ptr (Signal ()))
xwaylandSurfaceAssociate xsurface = pure (xsurface `plusPtr` #{offset struct wlr_xwayland_surface, events.associate})

-- | Emitted when the window loses its Wayland surface, which is still there while
-- the signal is handled. Remove every listener on it, and on the surface, by then.
xwaylandSurfaceDissociate :: (MonadIO m) => Ptr XwaylandSurface -> m (Ptr (Signal ()))
xwaylandSurfaceDissociate xsurface = pure (xsurface `plusPtr` #{offset struct wlr_xwayland_surface, events.dissociate})

-- | Emitted when the client asks for a position and a size, which it is not to
-- have unless the compositor says so ('xwaylandSurfaceConfigure'). The pointer
-- which comes with the signal is read with 'configureRequest'.
xwaylandSurfaceRequestConfigure :: (MonadIO m) => Ptr XwaylandSurface -> m (Ptr (Signal ConfigureRequest))
xwaylandSurfaceRequestConfigure xsurface = pure (xsurface `plusPtr` #{offset struct wlr_xwayland_surface, events.request_configure})

-- | Emitted when the client changes whether the window manager is to leave the
-- window alone (a menu, a tooltip).
xwaylandSurfaceSetOverrideRedirect :: (MonadIO m) => Ptr XwaylandSurface -> m (Ptr (Signal ()))
xwaylandSurfaceSetOverrideRedirect xsurface = pure (xsurface `plusPtr` #{offset struct wlr_xwayland_surface, events.set_override_redirect})

-- | The Wayland surface of the window. Nothing until it is associated, and after
-- it is dissociated.
xwaylandSurfaceSurface :: (MonadIO m) => Ptr XwaylandSurface -> m (Maybe (Ptr Surface))
xwaylandSurfaceSurface xsurface = liftIO $ do
  found <- peekByteOff xsurface #{offset struct wlr_xwayland_surface, surface}
  pure (if found == nullPtr then Nothing else Just found)

-- | Whether the window is one which the window manager is to leave alone: a menu,
-- a tooltip, a drop-down list. Its position is its own, in the coordinates of the X
-- screen.
xwaylandSurfaceOverrideRedirect :: (MonadIO m) => Ptr XwaylandSurface -> m Bool
xwaylandSurfaceOverrideRedirect xsurface = liftIO $ (/= 0) <$> (peekByteOff xsurface #{offset struct wlr_xwayland_surface, override_redirect} :: IO CBool)

foreign import capi unsafe "wlr/xwayland/xwayland.h wlr_xwayland_surface_has_window_type"
  c_surfaceHasWindowType :: Ptr XwaylandSurface -> CInt -> IO CBool

foreign import capi unsafe "wlr/xwayland/xwayland.h wlr_xwayland_surface_override_redirect_wants_focus"
  c_surfaceOverrideRedirectWantsFocus :: Ptr XwaylandSurface -> IO CBool

-- | Whether the window is a popup of another window: one which the window manager leaves alone
-- (see 'xwaylandSurfaceOverrideRedirect'), or one which it manages but whose type (@_NET_WM_WINDOW_TYPE@)
-- is a menu, a drop-down or pop-up menu, a combo box or a tooltip. A dialog is not.
xwaylandSurfaceIsPopup :: (MonadIO m) => Ptr XwaylandSurface -> m Bool
xwaylandSurfaceIsPopup xsurface = liftIO $ do
  override <- xwaylandSurfaceOverrideRedirect xsurface
  if override
    then pure True
    else or <$> mapM (fmap (/= 0) . c_surfaceHasWindowType xsurface) popupTypes
  where
    popupTypes =
      [ #{const WLR_XWAYLAND_NET_WM_WINDOW_TYPE_MENU},
        #{const WLR_XWAYLAND_NET_WM_WINDOW_TYPE_DROPDOWN_MENU},
        #{const WLR_XWAYLAND_NET_WM_WINDOW_TYPE_POPUP_MENU},
        #{const WLR_XWAYLAND_NET_WM_WINDOW_TYPE_TOOLTIP},
        #{const WLR_XWAYLAND_NET_WM_WINDOW_TYPE_COMBO}
      ]

-- | Whether the window is to get the keyboard focus: a window which is not a popup does, and a
-- popup does if its type says it wants it.
xwaylandSurfaceWantsFocus :: (MonadIO m) => Ptr XwaylandSurface -> m Bool
xwaylandSurfaceWantsFocus xsurface = liftIO $ do
  popup <- xwaylandSurfaceIsPopup xsurface
  if popup then (/= 0) <$> c_surfaceOverrideRedirectWantsFocus xsurface else pure True

-- | The position and the size which the window has in the X screen: (x, y, width, height).
xwaylandSurfaceGeometry :: (MonadIO m) => Ptr XwaylandSurface -> m (Int, Int, Int, Int)
xwaylandSurfaceGeometry xsurface = liftIO $ do
  x <- peekByteOff xsurface #{offset struct wlr_xwayland_surface, x} :: IO Int16
  y <- peekByteOff xsurface #{offset struct wlr_xwayland_surface, y} :: IO Int16
  width <- peekByteOff xsurface #{offset struct wlr_xwayland_surface, width} :: IO Word16
  height <- peekByteOff xsurface #{offset struct wlr_xwayland_surface, height} :: IO Word16
  pure (fromIntegral x, fromIntegral y, fromIntegral width, fromIntegral height)

-- | The window which this one is a transient for, if it says so.
xwaylandSurfaceParent :: (MonadIO m) => Ptr XwaylandSurface -> m (Maybe (Ptr XwaylandSurface))
xwaylandSurfaceParent xsurface = liftIO $ do
  found <- peekByteOff xsurface #{offset struct wlr_xwayland_surface, parent}
  pure (if found == nullPtr then Nothing else Just found)

xwaylandSurfaceTitle :: (MonadIO m) => Ptr XwaylandSurface -> m (Maybe String)
xwaylandSurfaceTitle xsurface = liftIO $ do
  title <- peekByteOff xsurface #{offset struct wlr_xwayland_surface, title} :: IO CString
  if title == nullPtr then pure Nothing else Just <$> peekCString title

-- | The class of the window (@WM_CLASS@), which names the application.
xwaylandSurfaceClass :: (MonadIO m) => Ptr XwaylandSurface -> m (Maybe String)
xwaylandSurfaceClass xsurface = liftIO $ do
  name <- peekByteOff xsurface #{offset struct wlr_xwayland_surface, class} :: IO CString
  if name == nullPtr then pure Nothing else Just <$> peekCString name

-- Safe: these send requests to the X server through the window manager of wlroots, which
-- may focus, unfocus and so unmap windows, and emits the signals of the surfaces.
foreign import capi safe "wlr/xwayland/xwayland.h wlr_xwayland_surface_configure"
  c_surfaceConfigure :: Ptr XwaylandSurface -> Int16 -> Int16 -> Word16 -> Word16 -> IO ()

-- | Gives the window a position and a size in the X screen, which the client is
-- told of.
xwaylandSurfaceConfigure :: (MonadIO m) => Ptr XwaylandSurface -> (Int, Int) -> (Int, Int) -> m ()
xwaylandSurfaceConfigure xsurface (x, y) (width, height) =
  liftIO $ c_surfaceConfigure xsurface (fromIntegral x) (fromIntegral y) (fromIntegral width) (fromIntegral height)

foreign import capi safe "wlr/xwayland/xwayland.h wlr_xwayland_surface_activate"
  c_surfaceActivate :: Ptr XwaylandSurface -> CBool -> IO ()

-- | Tells the client whether its window is the active one.
xwaylandSurfaceActivate :: (MonadIO m) => Ptr XwaylandSurface -> Bool -> m ()
xwaylandSurfaceActivate xsurface activated = liftIO $ c_surfaceActivate xsurface (if activated then 1 else 0)

foreign import capi safe "wlr/xwayland/xwayland.h wlr_xwayland_surface_offer_focus"
  c_surfaceOfferFocus :: Ptr XwaylandSurface -> IO ()

-- | Offers the keyboard focus to a window whose client decides for itself whether it
-- takes it.
xwaylandSurfaceOfferFocus :: (MonadIO m) => Ptr XwaylandSurface -> m ()
xwaylandSurfaceOfferFocus a = liftIO (c_surfaceOfferFocus a)

foreign import capi safe "wlr/xwayland/xwayland.h wlr_xwayland_surface_close"
  c_surfaceClose :: Ptr XwaylandSurface -> IO ()

-- | Asks the client to close the window.
xwaylandSurfaceClose :: (MonadIO m) => Ptr XwaylandSurface -> m ()
xwaylandSurfaceClose a = liftIO (c_surfaceClose a)

-- | What a client asked for with a request to configure its window.
data ConfigureRequest = ConfigureRequest
  { requestSurface :: Ptr XwaylandSurface,
    requestPosition :: (Int, Int),
    requestSize :: (Int, Int)
  }

-- | Reads what the signal of 'xwaylandSurfaceRequestConfigure' brings.
configureRequest :: (MonadIO m) => Ptr ConfigureRequest -> m ConfigureRequest
configureRequest event = liftIO $ do
  found <- peekByteOff event #{offset struct wlr_xwayland_surface_configure_event, surface}
  x <- peekByteOff event #{offset struct wlr_xwayland_surface_configure_event, x} :: IO Int16
  y <- peekByteOff event #{offset struct wlr_xwayland_surface_configure_event, y} :: IO Int16
  width <- peekByteOff event #{offset struct wlr_xwayland_surface_configure_event, width} :: IO Word16
  height <- peekByteOff event #{offset struct wlr_xwayland_surface_configure_event, height} :: IO Word16
  pure (ConfigureRequest found (fromIntegral x, fromIntegral y) (fromIntegral width, fromIntegral height))
