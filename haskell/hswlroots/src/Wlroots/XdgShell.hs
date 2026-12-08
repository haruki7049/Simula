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
  )
where

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Word (Word32)
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CBool (..), CInt (..))
import Foreign.Ptr (Ptr, nullPtr)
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
  c_xdgShellNewToplevel :: Ptr XdgShell -> IO (Ptr Signal)

-- | Emitted with a 'Toplevel' when a client creates a window.
xdgShellNewToplevel :: (MonadIO m) => Ptr XdgShell -> m (Ptr Signal)
xdgShellNewToplevel a = liftIO (c_xdgShellNewToplevel a)

foreign import ccall unsafe "hswlr_xdg_toplevel_surface"
  c_toplevelSurface :: Ptr Toplevel -> IO (Ptr Surface)

toplevelSurface :: (MonadIO m) => Ptr Toplevel -> m (Ptr Surface)
toplevelSurface a = liftIO (c_toplevelSurface a)

foreign import ccall unsafe "hswlr_xdg_toplevel_destroy"
  c_toplevelDestroy :: Ptr Toplevel -> IO (Ptr Signal)

-- | Emitted when the window is destroyed. Remove every listener on it, and on its
-- surface, by then.
toplevelDestroy :: (MonadIO m) => Ptr Toplevel -> m (Ptr Signal)
toplevelDestroy a = liftIO (c_toplevelDestroy a)

foreign import ccall unsafe "hswlr_xdg_toplevel_set_title"
  c_toplevelSetTitle :: Ptr Toplevel -> IO (Ptr Signal)

-- | Emitted when the client sets the title.
toplevelSetTitle :: (MonadIO m) => Ptr Toplevel -> m (Ptr Signal)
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
