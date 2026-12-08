{-# LANGUAGE ForeignFunctionInterface #-}

-- | The @xdg_shell@ protocol, through which clients get their windows.
module Wlroots.XdgShell
  ( XdgShell,
    xdgShellCreate,
    xdgShellNewToplevel,

    -- * Toplevels
    Toplevel,
    toplevelSurface,
    toplevelDestroy,
    toplevelSetTitle,
    toplevelTitle,
    toplevelInitialCommit,
    toplevelSetSize,
    toplevelSetActivated,
    toplevelSendClose,
    toplevelSetAppId,
    toplevelAppId,
    toplevelGeometry,
    toplevelSurfaceAt,
    toplevelPopupSurfaceAt,
    toplevelNewPopup,

    -- * Popups
    Popup,
    popupNewPopup,
    popupInitialCommit,
    popupScheduleConfigure,
    popupDestroy,
    popupSurface,
    popupParent,
    popupPosition,
    popupGeometry,
    popupSurfaceOrigin,
    popupSurfaceAt,
    popupPopupSurfaceAt,
  )
where

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Word (Word32)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CBool (..), CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Wlroots.Buffer (Box (..))
import Wlroots.Compositor (Surface)
import Wlroots.Wayland (Display, Signal)

-- | @struct wlr_xdg_shell@
data XdgShell

-- | @struct wlr_xdg_toplevel@
data Toplevel

foreign import ccall unsafe "wlr_xdg_shell_create"
  c_xdgShellCreate :: Ptr Display -> Word32 -> IO (Ptr XdgShell)

xdgShellCreate :: (MonadIO m) => Ptr Display -> Word32 -> m (Ptr XdgShell)
xdgShellCreate a b = liftIO (c_xdgShellCreate a b)

foreign import ccall unsafe "hswlr_xdg_shell_new_toplevel"
  c_xdgShellNewToplevel :: Ptr XdgShell -> IO (Ptr (Signal Toplevel))

-- | Emitted with a 'Toplevel' when a client creates a window.
xdgShellNewToplevel :: (MonadIO m) => Ptr XdgShell -> m (Ptr (Signal Toplevel))
xdgShellNewToplevel a = liftIO (c_xdgShellNewToplevel a)

foreign import ccall unsafe "hswlr_xdg_toplevel_surface"
  c_toplevelSurface :: Ptr Toplevel -> IO (Ptr Surface)

toplevelSurface :: (MonadIO m) => Ptr Toplevel -> m (Ptr Surface)
toplevelSurface a = liftIO (c_toplevelSurface a)

foreign import ccall unsafe "hswlr_xdg_toplevel_destroy"
  c_toplevelDestroy :: Ptr Toplevel -> IO (Ptr (Signal ()))

-- | Emitted when the window is destroyed. Remove every listener on it, and on its
-- surface, by then.
toplevelDestroy :: (MonadIO m) => Ptr Toplevel -> m (Ptr (Signal ()))
toplevelDestroy a = liftIO (c_toplevelDestroy a)

foreign import ccall unsafe "hswlr_xdg_toplevel_set_title"
  c_toplevelSetTitle :: Ptr Toplevel -> IO (Ptr (Signal ()))

-- | Emitted when the client sets the title.
toplevelSetTitle :: (MonadIO m) => Ptr Toplevel -> m (Ptr (Signal ()))
toplevelSetTitle a = liftIO (c_toplevelSetTitle a)

foreign import ccall unsafe "hswlr_xdg_toplevel_title"
  c_toplevelTitle :: Ptr Toplevel -> IO CString

toplevelTitle :: (MonadIO m) => Ptr Toplevel -> m (Maybe String)
toplevelTitle toplevel = liftIO $ do
  title <- c_toplevelTitle toplevel
  if title == nullPtr then pure Nothing else Just <$> peekCString title

foreign import ccall unsafe "hswlr_xdg_toplevel_initial_commit"
  c_toplevelInitialCommit :: Ptr Toplevel -> IO CInt

-- | Whether the commit being handled is the first one of the window, which the
-- compositor has to answer with 'toplevelSetSize'.
toplevelInitialCommit :: (MonadIO m) => Ptr Toplevel -> m Bool
toplevelInitialCommit toplevel = liftIO $ (/= 0) <$> c_toplevelInitialCommit toplevel

foreign import ccall unsafe "wlr_xdg_toplevel_set_size"
  c_toplevelSetSize :: Ptr Toplevel -> Word32 -> Word32 -> IO Word32

-- | Asks for the size, in surface coordinates. 0 by 0 leaves it to the client.
toplevelSetSize :: (MonadIO m) => Ptr Toplevel -> Int -> Int -> m ()
toplevelSetSize toplevel width height =
  liftIO $
    void (c_toplevelSetSize toplevel (fromIntegral width) (fromIntegral height))

foreign import ccall unsafe "wlr_xdg_toplevel_set_activated"
  c_toplevelSetActivated :: Ptr Toplevel -> CBool -> IO Word32

-- | Tells the client whether its window has the focus.
toplevelSetActivated :: (MonadIO m) => Ptr Toplevel -> Bool -> m ()
toplevelSetActivated toplevel activated =
  liftIO $
    void (c_toplevelSetActivated toplevel (if activated then 1 else 0))

foreign import ccall unsafe "wlr_xdg_toplevel_send_close"
  c_toplevelSendClose :: Ptr Toplevel -> IO ()

-- | Asks the client to close the window.
toplevelSendClose :: (MonadIO m) => Ptr Toplevel -> m ()
toplevelSendClose a = liftIO (c_toplevelSendClose a)

-- | @struct wlr_xdg_popup@, a menu, a tooltip or the like which a client opens
-- over one of its surfaces.
data Popup

-- App id, geometry and hit testing ----------------------------------------------

foreign import ccall unsafe "hswlr_xdg_toplevel_set_app_id"
  c_toplevelSetAppId :: Ptr Toplevel -> IO (Ptr (Signal ()))

-- | Emitted when the client sets the app id.
toplevelSetAppId :: (MonadIO m) => Ptr Toplevel -> m (Ptr (Signal ()))
toplevelSetAppId a = liftIO (c_toplevelSetAppId a)

foreign import ccall unsafe "hswlr_xdg_toplevel_app_id"
  c_toplevelAppId :: Ptr Toplevel -> IO CString

-- | The app id which the client has set, which names the application, as the
-- name of its desktop file does.
toplevelAppId :: (MonadIO m) => Ptr Toplevel -> m (Maybe String)
toplevelAppId toplevel = liftIO $ do
  appId <- c_toplevelAppId toplevel
  if appId == nullPtr then pure Nothing else Just <$> peekCString appId

foreign import ccall unsafe "hswlr_xdg_toplevel_geometry"
  c_toplevelGeometry :: Ptr Toplevel -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO ()

-- | The box of the window inside of its surface, in surface coordinates. A client
-- which draws around its window, with shadows for instance, does not count that
-- in. All zero until the client has said.
toplevelGeometry :: (MonadIO m) => Ptr Toplevel -> m Box
toplevelGeometry toplevel = liftIO (readBox (c_toplevelGeometry toplevel))

-- | Reads a box which a function writes through four pointers.
readBox :: (Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO ()) -> IO Box
readBox fill = alloca $ \x -> alloca $ \y -> alloca $ \width -> alloca $ \height -> do
  fill x y width height
  Box <$> peekInt x <*> peekInt y <*> peekInt width <*> peekInt height
  where
    peekInt pointer = fromIntegral <$> peek pointer

-- | What a function which looks for the surface at a position takes and gives.
type SurfaceAt a = Ptr a -> Double -> Double -> Ptr Double -> Ptr Double -> IO (Ptr Surface)

-- | The surface found, and the position in the coordinates of that surface.
surfaceAt :: SurfaceAt a -> Ptr a -> Double -> Double -> IO (Maybe (Ptr Surface, Double, Double))
surfaceAt find owner x y = alloca $ \subX -> alloca $ \subY -> do
  surface <- find owner x y subX subY
  if surface == nullPtr
    then pure Nothing
    else do
      sx <- peek subX
      sy <- peek subY
      pure (Just (surface, sx, sy))

foreign import ccall unsafe "hswlr_xdg_toplevel_surface_at"
  c_toplevelSurfaceAt :: SurfaceAt Toplevel

-- | The surface of the window, or of one of its subsurfaces, at the position in
-- the coordinates of the window surface. It gives that surface, and the position in
-- its coordinates, which 'Wlroots.Seat.pointerNotifyEnter' takes. The popups are
-- not looked at; see 'toplevelPopupSurfaceAt'.
toplevelSurfaceAt :: (MonadIO m) => Ptr Toplevel -> Double -> Double -> m (Maybe (Ptr Surface, Double, Double))
toplevelSurfaceAt toplevel x y = liftIO (surfaceAt c_toplevelSurfaceAt toplevel x y)

foreign import ccall unsafe "hswlr_xdg_toplevel_popup_surface_at"
  c_toplevelPopupSurfaceAt :: SurfaceAt Toplevel

-- | The same, but for the popups of the window, and the popups of those, which are
-- in front of the window.
toplevelPopupSurfaceAt :: (MonadIO m) => Ptr Toplevel -> Double -> Double -> m (Maybe (Ptr Surface, Double, Double))
toplevelPopupSurfaceAt toplevel x y = liftIO (surfaceAt c_toplevelPopupSurfaceAt toplevel x y)

-- Popups ------------------------------------------------------------------------

foreign import ccall unsafe "hswlr_xdg_toplevel_new_popup"
  c_toplevelNewPopup :: Ptr Toplevel -> IO (Ptr (Signal Popup))

-- | Emitted with a 'Popup' when the window gets a popup. The popup is not mapped
-- yet.
toplevelNewPopup :: (MonadIO m) => Ptr Toplevel -> m (Ptr (Signal Popup))
toplevelNewPopup a = liftIO (c_toplevelNewPopup a)

foreign import ccall unsafe "hswlr_xdg_popup_new_popup"
  c_popupNewPopup :: Ptr Popup -> IO (Ptr (Signal Popup))

-- | Emitted when the popup gets a popup of its own.
popupNewPopup :: (MonadIO m) => Ptr Popup -> m (Ptr (Signal Popup))
popupNewPopup a = liftIO (c_popupNewPopup a)

foreign import ccall unsafe "hswlr_xdg_popup_destroy"
  c_popupDestroy :: Ptr Popup -> IO (Ptr (Signal ()))

-- | Emitted when the popup is destroyed. Remove every listener on it, and on its
-- surface, by then.
popupDestroy :: (MonadIO m) => Ptr Popup -> m (Ptr (Signal ()))
popupDestroy a = liftIO (c_popupDestroy a)

foreign import ccall unsafe "hswlr_xdg_popup_surface"
  c_popupSurface :: Ptr Popup -> IO (Ptr Surface)

popupSurface :: (MonadIO m) => Ptr Popup -> m (Ptr Surface)
popupSurface a = liftIO (c_popupSurface a)

foreign import ccall unsafe "hswlr_xdg_popup_parent"
  c_popupParent :: Ptr Popup -> IO (Ptr Surface)

-- | The surface which the popup belongs to: the one of a window, or of another
-- popup. Nothing if that is gone.
popupParent :: (MonadIO m) => Ptr Popup -> m (Maybe (Ptr Surface))
popupParent popup = liftIO $ do
  parent <- c_popupParent popup
  pure (if parent == nullPtr then Nothing else Just parent)

foreign import ccall unsafe "hswlr_xdg_popup_position"
  c_popupPosition :: Ptr Popup -> Ptr Double -> Ptr Double -> IO ()

-- | Where the popup is, in the coordinates of its parent surface.
popupPosition :: (MonadIO m) => Ptr Popup -> m (Double, Double)
popupPosition popup = liftIO $ alloca $ \x -> alloca $ \y -> do
  c_popupPosition popup x y
  (,) <$> peek x <*> peek y

foreign import ccall unsafe "hswlr_xdg_popup_geometry"
  c_popupGeometry :: Ptr Popup -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO ()

-- | The box of the popup inside of its surface, like 'toplevelGeometry'.
popupGeometry :: (MonadIO m) => Ptr Popup -> m Box
popupGeometry popup = liftIO (readBox (c_popupGeometry popup))

foreign import ccall unsafe "hswlr_xdg_popup_surface_origin"
  c_popupSurfaceOrigin :: Ptr Popup -> Ptr Double -> Ptr Double -> IO ()

-- | Where the surface of the popup is, in the coordinates of the surface of the
-- window which it belongs to, however many popups are in between. 'popupPosition'
-- is in the coordinates of the parent of the popup, which may be another popup.
popupSurfaceOrigin :: (MonadIO m) => Ptr Popup -> m (Double, Double)
popupSurfaceOrigin popup = liftIO $ alloca $ \x -> alloca $ \y -> do
  c_popupSurfaceOrigin popup x y
  (,) <$> peek x <*> peek y

foreign import ccall unsafe "hswlr_xdg_popup_surface_at"
  c_popupSurfaceAt :: SurfaceAt Popup

-- | Like 'toplevelSurfaceAt', for the surface of the popup and its subsurfaces.
popupSurfaceAt :: (MonadIO m) => Ptr Popup -> Double -> Double -> m (Maybe (Ptr Surface, Double, Double))
popupSurfaceAt popup x y = liftIO (surfaceAt c_popupSurfaceAt popup x y)

foreign import ccall unsafe "hswlr_xdg_popup_popup_surface_at"
  c_popupPopupSurfaceAt :: SurfaceAt Popup

-- | Like 'toplevelPopupSurfaceAt', for the popups of the popup.
popupPopupSurfaceAt :: (MonadIO m) => Ptr Popup -> Double -> Double -> m (Maybe (Ptr Surface, Double, Double))
popupPopupSurfaceAt popup x y = liftIO (surfaceAt c_popupPopupSurfaceAt popup x y)

foreign import ccall unsafe "hswlr_xdg_popup_initial_commit"
  c_popupInitialCommit :: Ptr Popup -> IO CInt

-- | Whether the commit being handled is the first one of the popup, which the
-- compositor has to answer with 'popupScheduleConfigure'. Until it does, the
-- client does not get to draw the popup.
popupInitialCommit :: (MonadIO m) => Ptr Popup -> m Bool
popupInitialCommit popup = liftIO $ (/= 0) <$> c_popupInitialCommit popup

foreign import ccall unsafe "hswlr_xdg_popup_schedule_configure"
  c_popupScheduleConfigure :: Ptr Popup -> IO ()

-- | Sends the popup its configure event, with the position and the size which the
-- client asked for. A popup is shown only after it has been configured.
popupScheduleConfigure :: (MonadIO m) => Ptr Popup -> m ()
popupScheduleConfigure popup = liftIO (c_popupScheduleConfigure popup)
