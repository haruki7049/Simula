{-# LANGUAGE CApiFFI #-}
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

#include <wlr/types/wlr_xdg_shell.h>

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Word (Word32)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CBool (..), CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff)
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

-- | Emitted with a 'Toplevel' when a client creates a window.
xdgShellNewToplevel :: (MonadIO m) => Ptr XdgShell -> m (Ptr (Signal Toplevel))
xdgShellNewToplevel shell = pure (shell `plusPtr` #{offset struct wlr_xdg_shell, events.new_toplevel})

toplevelSurface :: (MonadIO m) => Ptr Toplevel -> m (Ptr Surface)
toplevelSurface toplevel = liftIO $ do
  base <- peekByteOff toplevel #{offset struct wlr_xdg_toplevel, base} :: IO (Ptr ())
  peekByteOff base #{offset struct wlr_xdg_surface, surface}

-- | Emitted when the window is destroyed. Remove every listener on it, and on its
-- surface, by then.
toplevelDestroy :: (MonadIO m) => Ptr Toplevel -> m (Ptr (Signal ()))
toplevelDestroy toplevel = pure (toplevel `plusPtr` #{offset struct wlr_xdg_toplevel, events.destroy})

-- | Emitted when the client sets the title.
toplevelSetTitle :: (MonadIO m) => Ptr Toplevel -> m (Ptr (Signal ()))
toplevelSetTitle toplevel = pure (toplevel `plusPtr` #{offset struct wlr_xdg_toplevel, events.set_title})

toplevelTitle :: (MonadIO m) => Ptr Toplevel -> m (Maybe String)
toplevelTitle toplevel = liftIO $ do
  title <- peekByteOff toplevel #{offset struct wlr_xdg_toplevel, title} :: IO CString
  if title == nullPtr then pure Nothing else Just <$> peekCString title

-- | Whether the commit being handled is the first one of the window, which the
-- compositor has to answer with 'toplevelSetSize'.
toplevelInitialCommit :: (MonadIO m) => Ptr Toplevel -> m Bool
toplevelInitialCommit toplevel = liftIO $ do
  base <- peekByteOff toplevel #{offset struct wlr_xdg_toplevel, base} :: IO (Ptr ())
  (/= 0) <$> (peekByteOff base #{offset struct wlr_xdg_surface, initial_commit} :: IO CBool)

-- Unsafe: it only schedules a configure event, and emits no signal.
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

-- | Emitted when the client sets the app id.
toplevelSetAppId :: (MonadIO m) => Ptr Toplevel -> m (Ptr (Signal ()))
toplevelSetAppId toplevel = pure (toplevel `plusPtr` #{offset struct wlr_xdg_toplevel, events.set_app_id})

-- | The app id which the client has set, which names the application, as the
-- name of its desktop file does.
toplevelAppId :: (MonadIO m) => Ptr Toplevel -> m (Maybe String)
toplevelAppId toplevel = liftIO $ do
  appId <- peekByteOff toplevel #{offset struct wlr_xdg_toplevel, app_id} :: IO CString
  if appId == nullPtr then pure Nothing else Just <$> peekCString appId

-- | The box of the window inside of its surface, in surface coordinates. A client
-- which draws around its window, with shadows for instance, does not count that
-- in. All zero until the client has said.
toplevelGeometry :: (MonadIO m) => Ptr Toplevel -> m Box
toplevelGeometry toplevel = liftIO $ do
  base <- peekByteOff toplevel #{offset struct wlr_xdg_toplevel, base} :: IO (Ptr ())
  readBox (base `plusPtr` #{offset struct wlr_xdg_surface, geometry})

-- | Reads a @struct wlr_box@.
readBox :: Ptr () -> IO Box
readBox box = do
  x <- peekByteOff box #{offset struct wlr_box, x} :: IO CInt
  y <- peekByteOff box #{offset struct wlr_box, y} :: IO CInt
  width <- peekByteOff box #{offset struct wlr_box, width} :: IO CInt
  height <- peekByteOff box #{offset struct wlr_box, height} :: IO CInt
  pure (Box (fromIntegral x) (fromIntegral y) (fromIntegral width) (fromIntegral height))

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

-- The hit tests only read the tree of the surfaces.
foreign import capi unsafe "wlr/types/wlr_xdg_shell.h wlr_xdg_surface_surface_at"
  c_xdgSurfaceSurfaceAt :: Ptr () -> Double -> Double -> Ptr Double -> Ptr Double -> IO (Ptr Surface)

foreign import capi unsafe "wlr/types/wlr_xdg_shell.h wlr_xdg_surface_popup_surface_at"
  c_xdgSurfacePopupSurfaceAt :: Ptr () -> Double -> Double -> Ptr Double -> Ptr Double -> IO (Ptr Surface)

-- | The @struct wlr_xdg_surface@ of a toplevel and of a popup, which is where the hit tests start.
class HasBase a where
  baseOf :: Ptr a -> IO (Ptr ())

instance HasBase Toplevel where
  baseOf toplevel = peekByteOff toplevel #{offset struct wlr_xdg_toplevel, base}

instance HasBase Popup where
  baseOf popup = peekByteOff popup #{offset struct wlr_xdg_popup, base}

c_toplevelSurfaceAt :: SurfaceAt Toplevel
c_toplevelSurfaceAt toplevel x y subX subY = baseOf toplevel >>= \base -> c_xdgSurfaceSurfaceAt base x y subX subY

c_toplevelPopupSurfaceAt :: SurfaceAt Toplevel
c_toplevelPopupSurfaceAt toplevel x y subX subY = baseOf toplevel >>= \base -> c_xdgSurfacePopupSurfaceAt base x y subX subY

c_popupSurfaceAt :: SurfaceAt Popup
c_popupSurfaceAt popup x y subX subY = baseOf popup >>= \base -> c_xdgSurfaceSurfaceAt base x y subX subY

c_popupPopupSurfaceAt :: SurfaceAt Popup
c_popupPopupSurfaceAt popup x y subX subY = baseOf popup >>= \base -> c_xdgSurfacePopupSurfaceAt base x y subX subY

-- | The surface of the window, or of one of its subsurfaces, at the position in
-- the coordinates of the window surface. It gives that surface, and the position in
-- its coordinates, which 'Wlroots.Seat.pointerNotifyEnter' takes. The popups are
-- not looked at; see 'toplevelPopupSurfaceAt'.
toplevelSurfaceAt :: (MonadIO m) => Ptr Toplevel -> Double -> Double -> m (Maybe (Ptr Surface, Double, Double))
toplevelSurfaceAt toplevel x y = liftIO (surfaceAt c_toplevelSurfaceAt toplevel x y)

-- | The same, but for the popups of the window, and the popups of those, which are
-- in front of the window.
toplevelPopupSurfaceAt :: (MonadIO m) => Ptr Toplevel -> Double -> Double -> m (Maybe (Ptr Surface, Double, Double))
toplevelPopupSurfaceAt toplevel x y = liftIO (surfaceAt c_toplevelPopupSurfaceAt toplevel x y)

-- Popups ------------------------------------------------------------------------

-- | Emitted with a 'Popup' when the window gets a popup. The popup is not mapped
-- yet.
toplevelNewPopup :: (MonadIO m) => Ptr Toplevel -> m (Ptr (Signal Popup))
toplevelNewPopup toplevel = liftIO $ do
  base <- baseOf toplevel
  pure (base `plusPtr` #{offset struct wlr_xdg_surface, events.new_popup})

-- | Emitted when the popup gets a popup of its own.
popupNewPopup :: (MonadIO m) => Ptr Popup -> m (Ptr (Signal Popup))
popupNewPopup popup = liftIO $ do
  base <- baseOf popup
  pure (base `plusPtr` #{offset struct wlr_xdg_surface, events.new_popup})

-- | Emitted when the popup is destroyed. Remove every listener on it, and on its
-- surface, by then.
popupDestroy :: (MonadIO m) => Ptr Popup -> m (Ptr (Signal ()))
popupDestroy popup = pure (popup `plusPtr` #{offset struct wlr_xdg_popup, events.destroy})

popupSurface :: (MonadIO m) => Ptr Popup -> m (Ptr Surface)
popupSurface popup = liftIO $ do
  base <- baseOf popup
  peekByteOff base #{offset struct wlr_xdg_surface, surface}

-- | The surface which the popup belongs to: the one of a window, or of another
-- popup. Nothing if that is gone.
popupParent :: (MonadIO m) => Ptr Popup -> m (Maybe (Ptr Surface))
popupParent popup = liftIO $ do
  parent <- peekByteOff popup #{offset struct wlr_xdg_popup, parent}
  pure (if parent == nullPtr then Nothing else Just parent)

foreign import capi unsafe "wlr/types/wlr_xdg_shell.h wlr_xdg_popup_get_position"
  c_popupGetPosition :: Ptr Popup -> Ptr Double -> Ptr Double -> IO ()

-- | Where the popup is, in the coordinates of its parent surface.
popupPosition :: (MonadIO m) => Ptr Popup -> m (Double, Double)
popupPosition popup = liftIO $ alloca $ \x -> alloca $ \y -> do
  c_popupGetPosition popup x y
  (,) <$> peek x <*> peek y

-- | The box of the popup inside of its surface, like 'toplevelGeometry'.
popupGeometry :: (MonadIO m) => Ptr Popup -> m Box
popupGeometry popup = liftIO $ do
  base <- baseOf popup
  readBox (base `plusPtr` #{offset struct wlr_xdg_surface, geometry})

foreign import capi unsafe "wlr/types/wlr_xdg_shell.h wlr_xdg_popup_try_from_wlr_surface"
  c_popupTryFromSurface :: Ptr Surface -> IO (Ptr Popup)

-- | Where the surface of the popup is, in the coordinates of the surface of the
-- window which it belongs to, however many popups are in between. 'popupPosition'
-- is in the coordinates of the parent of the popup, which may be another popup.
popupSurfaceOrigin :: (MonadIO m) => Ptr Popup -> m (Double, Double)
popupSurfaceOrigin popup = liftIO $ do
  (x, y) <- popupPosition popup
  -- The position of a popup is in the coordinates of its parent surface, so those of the popups
  -- above it are added
  let climb above (accumulatedX, accumulatedY) =
        if above == nullPtr
          then pure (accumulatedX, accumulatedY)
          else do
            (aboveX, aboveY) <- popupPosition above
            parent <- peekByteOff above #{offset struct wlr_xdg_popup, parent}
            next <- c_popupTryFromSurface parent
            climb next (accumulatedX + aboveX, accumulatedY + aboveY)
  parent <- peekByteOff popup #{offset struct wlr_xdg_popup, parent}
  first <- c_popupTryFromSurface parent
  climb first (x, y)

-- | Like 'toplevelSurfaceAt', for the surface of the popup and its subsurfaces.
popupSurfaceAt :: (MonadIO m) => Ptr Popup -> Double -> Double -> m (Maybe (Ptr Surface, Double, Double))
popupSurfaceAt popup x y = liftIO (surfaceAt c_popupSurfaceAt popup x y)

-- | Like 'toplevelPopupSurfaceAt', for the popups of the popup.
popupPopupSurfaceAt :: (MonadIO m) => Ptr Popup -> Double -> Double -> m (Maybe (Ptr Surface, Double, Double))
popupPopupSurfaceAt popup x y = liftIO (surfaceAt c_popupPopupSurfaceAt popup x y)

-- | Whether the commit being handled is the first one of the popup, which the
-- compositor has to answer with 'popupScheduleConfigure'. Until it does, the
-- client does not get to draw the popup.
popupInitialCommit :: (MonadIO m) => Ptr Popup -> m Bool
popupInitialCommit popup = liftIO $ do
  base <- baseOf popup
  (/= 0) <$> (peekByteOff base #{offset struct wlr_xdg_surface, initial_commit} :: IO CBool)

-- Unsafe: it only schedules the configure event, and emits no signal.
foreign import capi unsafe "wlr/types/wlr_xdg_shell.h wlr_xdg_surface_schedule_configure"
  c_xdgSurfaceScheduleConfigure :: Ptr () -> IO Word32

-- | Sends the popup its configure event, with the position and the size which the
-- client asked for. A popup is shown only after it has been configured.
popupScheduleConfigure :: (MonadIO m) => Ptr Popup -> m ()
popupScheduleConfigure popup = liftIO $ baseOf popup >>= void . c_xdgSurfaceScheduleConfigure
