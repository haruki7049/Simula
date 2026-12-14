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

import Control.Monad.IO.Class (MonadIO (..))
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Wlroots.Compositor (Compositor, Surface)
import Wlroots.Seat (Seat)
import Wlroots.Wayland (Display, Signal)

-- | @struct wlr_xwayland@
data Xwayland

-- | @struct wlr_xwayland_surface@, a window of an X11 client
data XwaylandSurface

foreign import ccall unsafe "hswlr_xwayland_create"
  c_xwaylandCreate :: Ptr Display -> Ptr Compositor -> CInt -> IO (Ptr Xwayland)

-- | Creates the X server and the window manager. Lazy, the X server is started
-- only when an X11 client connects to its socket, which is opened at once. Nothing
-- if the sockets could not be opened.
xwaylandCreate :: (MonadIO m) => Ptr Display -> Ptr Compositor -> Bool -> m (Maybe (Ptr Xwayland))
xwaylandCreate display compositor lazy = liftIO $ do
  found <- c_xwaylandCreate display compositor (if lazy then 1 else 0)
  pure (if found == nullPtr then Nothing else Just found)

foreign import ccall unsafe "wlr_xwayland_destroy"
  c_xwaylandDestroy :: Ptr Xwayland -> IO ()

-- | Stops the X server, and destroys its windows.
xwaylandDestroy :: (MonadIO m) => Ptr Xwayland -> m ()
xwaylandDestroy a = liftIO (c_xwaylandDestroy a)

foreign import ccall unsafe "hswlr_xwayland_set_seat"
  c_xwaylandSetSeat :: Ptr Xwayland -> Ptr Seat -> IO ()

-- | Lets the X clients have the keyboard focus and the selection of the seat.
xwaylandSetSeat :: (MonadIO m) => Ptr Xwayland -> Ptr Seat -> m ()
xwaylandSetSeat a b = liftIO (c_xwaylandSetSeat a b)

foreign import ccall unsafe "hswlr_xwayland_display_name"
  c_xwaylandDisplayName :: Ptr Xwayland -> IO CString

-- | What @DISPLAY@ is to be for the clients which are to use the X server, like @:0@.
xwaylandDisplayName :: (MonadIO m) => Ptr Xwayland -> m (Maybe String)
xwaylandDisplayName xwayland = liftIO $ do
  name <- c_xwaylandDisplayName xwayland
  if name == nullPtr then pure Nothing else Just <$> peekCString name

foreign import ccall unsafe "hswlr_xwayland_new_surface"
  c_xwaylandNewSurface :: Ptr Xwayland -> IO (Ptr (Signal XwaylandSurface))

-- | Emitted with an 'XwaylandSurface' when an X11 client creates a window. It has
-- no Wayland surface until 'xwaylandSurfaceAssociate'.
xwaylandNewSurface :: (MonadIO m) => Ptr Xwayland -> m (Ptr (Signal XwaylandSurface))
xwaylandNewSurface a = liftIO (c_xwaylandNewSurface a)

foreign import ccall unsafe "hswlr_xwayland_ready"
  c_xwaylandReady :: Ptr Xwayland -> IO (Ptr (Signal ()))

-- | Emitted when the X server is running and the window manager has started.
xwaylandReady :: (MonadIO m) => Ptr Xwayland -> m (Ptr (Signal ()))
xwaylandReady a = liftIO (c_xwaylandReady a)

-- Surfaces ---------------------------------------------------------------------

foreign import ccall unsafe "hswlr_xwayland_surface_destroy"
  c_surfaceDestroy :: Ptr XwaylandSurface -> IO (Ptr (Signal ()))

-- | Emitted when the window is destroyed. Remove every listener on it by then.
xwaylandSurfaceDestroy :: (MonadIO m) => Ptr XwaylandSurface -> m (Ptr (Signal ()))
xwaylandSurfaceDestroy a = liftIO (c_surfaceDestroy a)

foreign import ccall unsafe "hswlr_xwayland_surface_associate"
  c_surfaceAssociate :: Ptr XwaylandSurface -> IO (Ptr (Signal ()))

-- | Emitted when the window gets its Wayland surface ('xwaylandSurfaceSurface').
xwaylandSurfaceAssociate :: (MonadIO m) => Ptr XwaylandSurface -> m (Ptr (Signal ()))
xwaylandSurfaceAssociate a = liftIO (c_surfaceAssociate a)

foreign import ccall unsafe "hswlr_xwayland_surface_dissociate"
  c_surfaceDissociate :: Ptr XwaylandSurface -> IO (Ptr (Signal ()))

-- | Emitted when the window loses its Wayland surface, which is still there while
-- the signal is handled. Remove every listener on it, and on the surface, by then.
xwaylandSurfaceDissociate :: (MonadIO m) => Ptr XwaylandSurface -> m (Ptr (Signal ()))
xwaylandSurfaceDissociate a = liftIO (c_surfaceDissociate a)

foreign import ccall unsafe "hswlr_xwayland_surface_request_configure"
  c_surfaceRequestConfigure :: Ptr XwaylandSurface -> IO (Ptr (Signal ConfigureRequest))

-- | Emitted when the client asks for a position and a size, which it is not to
-- have unless the compositor says so ('xwaylandSurfaceConfigure'). The pointer
-- which comes with the signal is read with 'configureRequest'.
xwaylandSurfaceRequestConfigure :: (MonadIO m) => Ptr XwaylandSurface -> m (Ptr (Signal ConfigureRequest))
xwaylandSurfaceRequestConfigure a = liftIO (c_surfaceRequestConfigure a)

foreign import ccall unsafe "hswlr_xwayland_surface_set_override_redirect"
  c_surfaceSetOverrideRedirect :: Ptr XwaylandSurface -> IO (Ptr (Signal ()))

-- | Emitted when the client changes whether the window manager is to leave the
-- window alone (a menu, a tooltip).
xwaylandSurfaceSetOverrideRedirect :: (MonadIO m) => Ptr XwaylandSurface -> m (Ptr (Signal ()))
xwaylandSurfaceSetOverrideRedirect a = liftIO (c_surfaceSetOverrideRedirect a)

foreign import ccall unsafe "hswlr_xwayland_surface_surface"
  c_surfaceSurface :: Ptr XwaylandSurface -> IO (Ptr Surface)

-- | The Wayland surface of the window. Nothing until it is associated, and after
-- it is dissociated.
xwaylandSurfaceSurface :: (MonadIO m) => Ptr XwaylandSurface -> m (Maybe (Ptr Surface))
xwaylandSurfaceSurface xsurface = liftIO $ do
  found <- c_surfaceSurface xsurface
  pure (if found == nullPtr then Nothing else Just found)

foreign import ccall unsafe "hswlr_xwayland_surface_override_redirect"
  c_surfaceOverrideRedirect :: Ptr XwaylandSurface -> IO CInt

-- | Whether the window is one which the window manager is to leave alone: a menu,
-- a tooltip, a drop-down list. Its position is its own, in the coordinates of the X
-- screen.
xwaylandSurfaceOverrideRedirect :: (MonadIO m) => Ptr XwaylandSurface -> m Bool
xwaylandSurfaceOverrideRedirect xsurface = liftIO $ (/= 0) <$> c_surfaceOverrideRedirect xsurface

foreign import ccall unsafe "hswlr_xwayland_surface_is_popup"
  c_surfaceIsPopup :: Ptr XwaylandSurface -> IO CInt

-- | Whether the window is a popup of another window: one which the window manager leaves alone
-- (see 'xwaylandSurfaceOverrideRedirect'), or one which it manages but whose type (@_NET_WM_WINDOW_TYPE@)
-- is a menu, a drop-down or pop-up menu, a combo box or a tooltip. A dialog is not.
xwaylandSurfaceIsPopup :: (MonadIO m) => Ptr XwaylandSurface -> m Bool
xwaylandSurfaceIsPopup xsurface = liftIO $ (/= 0) <$> c_surfaceIsPopup xsurface

foreign import ccall unsafe "hswlr_xwayland_surface_wants_focus"
  c_surfaceWantsFocus :: Ptr XwaylandSurface -> IO CInt

-- | Whether the window is to get the keyboard focus: a window which is not a popup does, and a
-- popup does if its type says it wants it.
xwaylandSurfaceWantsFocus :: (MonadIO m) => Ptr XwaylandSurface -> m Bool
xwaylandSurfaceWantsFocus xsurface = liftIO $ (/= 0) <$> c_surfaceWantsFocus xsurface

foreign import ccall unsafe "hswlr_xwayland_surface_geometry"
  c_surfaceGeometry :: Ptr XwaylandSurface -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO ()

-- | The position and the size which the window has in the X screen: (x, y, width, height).
xwaylandSurfaceGeometry :: (MonadIO m) => Ptr XwaylandSurface -> m (Int, Int, Int, Int)
xwaylandSurfaceGeometry xsurface = liftIO $ alloca $ \x -> alloca $ \y -> alloca $ \width -> alloca $ \height -> do
  c_surfaceGeometry xsurface x y width height
  (,,,) <$> peekInt x <*> peekInt y <*> peekInt width <*> peekInt height
  where
    peekInt pointer = fromIntegral <$> peek pointer

foreign import ccall unsafe "hswlr_xwayland_surface_parent"
  c_surfaceParent :: Ptr XwaylandSurface -> IO (Ptr XwaylandSurface)

-- | The window which this one is a transient for, if it says so.
xwaylandSurfaceParent :: (MonadIO m) => Ptr XwaylandSurface -> m (Maybe (Ptr XwaylandSurface))
xwaylandSurfaceParent xsurface = liftIO $ do
  found <- c_surfaceParent xsurface
  pure (if found == nullPtr then Nothing else Just found)

foreign import ccall unsafe "hswlr_xwayland_surface_title"
  c_surfaceTitle :: Ptr XwaylandSurface -> IO CString

xwaylandSurfaceTitle :: (MonadIO m) => Ptr XwaylandSurface -> m (Maybe String)
xwaylandSurfaceTitle xsurface = liftIO $ do
  title <- c_surfaceTitle xsurface
  if title == nullPtr then pure Nothing else Just <$> peekCString title

foreign import ccall unsafe "hswlr_xwayland_surface_class"
  c_surfaceClass :: Ptr XwaylandSurface -> IO CString

-- | The class of the window (@WM_CLASS@), which names the application.
xwaylandSurfaceClass :: (MonadIO m) => Ptr XwaylandSurface -> m (Maybe String)
xwaylandSurfaceClass xsurface = liftIO $ do
  name <- c_surfaceClass xsurface
  if name == nullPtr then pure Nothing else Just <$> peekCString name

foreign import ccall unsafe "hswlr_xwayland_surface_configure"
  c_surfaceConfigure :: Ptr XwaylandSurface -> CInt -> CInt -> CInt -> CInt -> IO ()

-- | Gives the window a position and a size in the X screen, which the client is
-- told of.
xwaylandSurfaceConfigure :: (MonadIO m) => Ptr XwaylandSurface -> (Int, Int) -> (Int, Int) -> m ()
xwaylandSurfaceConfigure xsurface (x, y) (width, height) =
  liftIO $ c_surfaceConfigure xsurface (fromIntegral x) (fromIntegral y) (fromIntegral width) (fromIntegral height)

foreign import ccall unsafe "hswlr_xwayland_surface_activate"
  c_surfaceActivate :: Ptr XwaylandSurface -> CInt -> IO ()

-- | Tells the client whether its window is the active one.
xwaylandSurfaceActivate :: (MonadIO m) => Ptr XwaylandSurface -> Bool -> m ()
xwaylandSurfaceActivate xsurface activated = liftIO $ c_surfaceActivate xsurface (if activated then 1 else 0)

foreign import ccall unsafe "hswlr_xwayland_surface_offer_focus"
  c_surfaceOfferFocus :: Ptr XwaylandSurface -> IO ()

-- | Offers the keyboard focus to a window whose client decides for itself whether it
-- takes it.
xwaylandSurfaceOfferFocus :: (MonadIO m) => Ptr XwaylandSurface -> m ()
xwaylandSurfaceOfferFocus a = liftIO (c_surfaceOfferFocus a)

foreign import ccall unsafe "hswlr_xwayland_surface_close"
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

foreign import ccall unsafe "hswlr_xwayland_configure_event"
  c_configureEvent :: Ptr ConfigureRequest -> Ptr (Ptr XwaylandSurface) -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO ()

-- | Reads what the signal of 'xwaylandSurfaceRequestConfigure' brings.
configureRequest :: (MonadIO m) => Ptr ConfigureRequest -> m ConfigureRequest
configureRequest event = liftIO $ alloca $ \surface -> alloca $ \x -> alloca $ \y -> alloca $ \width -> alloca $ \height -> do
  c_configureEvent event surface x y width height
  found <- peek surface
  ConfigureRequest found <$> ((,) <$> peekInt x <*> peekInt y) <*> ((,) <$> peekInt width <*> peekInt height)
  where
    peekInt pointer = fromIntegral <$> peek pointer
