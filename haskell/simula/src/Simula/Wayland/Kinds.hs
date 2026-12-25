-- | What each kind of window does, in one place: a new kind is added here, and the compiler says
-- where it has not been told what to do (no function has a default alternative). The kinds are
-- those of 'Kind' in "Simula.Wayland.Types".
module Simula.Wayland.Kinds
  ( isInitialCommit,
    answerInitialCommit,
    answerCommit,
    wantsFocus,
    setActivated,
    followsHead,
    offsetOnParent,
    isManaged,
    managedSize,
    askForSize,
    closeWindow,
  )
where

import Control.Monad (when)
import Foreign.Ptr (Ptr)
import Godot.Core (GodotM)
import Simula.Wayland.Stack (layerSize)
import Simula.Wayland.Types
  ( Kind (..),
    Live (..),
    Server,
    Window (..),
    getLive,
    outputHeight,
    outputWidth,
  )
import Simula.Window (initialSize, viewWidth)
import UnliftIO.IORef (readIORef)
import Wlroots.Buffer (Box (Box))
import Wlroots.Compositor (subsurfacePosition)
import Wlroots.LayerShell
  ( KeyboardInteractivity (NoKeyboard),
    LayerSurface,
    layerSurfaceClose,
    layerSurfaceConfigure,
    layerSurfaceDesiredSize,
    layerSurfaceInitialCommit,
    layerSurfaceKeyboardInteractivity,
    layerSurfaceLayer,
    layerSurfaceSizeChanged,
  )
import Wlroots.XdgShell
  ( popupInitialCommit,
    popupParent,
    popupPosition,
    popupScheduleConfigure,
    toplevelGeometry,
    toplevelInitialCommit,
    toplevelSendClose,
    toplevelSetActivated,
    toplevelSetSize,
  )
import Wlroots.Xwayland
  ( xwaylandSurfaceActivate,
    xwaylandSurfaceClose,
    xwaylandSurfaceConfigure,
    xwaylandSurfaceGeometry,
    xwaylandSurfaceIsPopup,
    xwaylandSurfaceWantsFocus,
  )

-- | Whether the window takes the keyboard: a window of a client does, a layer surface
-- does if it asks for it, a window of an X11 client does unless the window manager leaves it alone
-- and its type does not say it wants it, and a popup or a subsurface never does.
wantsFocus :: Window -> GodotM Bool
wantsFocus window = case windowKind window of
  KindToplevel _ -> pure True
  KindLayer layer -> (/= NoKeyboard) <$> layerSurfaceKeyboardInteractivity layer
  KindXwayland xsurface -> xwaylandSurfaceWantsFocus xsurface
  KindPopup _ -> pure False
  KindSubsurface _ -> pure False
  KindDragIcon -> pure False
  KindInputPopup _ _ -> pure False

-- | Tells the client whether its window has the focus. Only a window of a client has
-- one; a popup or a subsurface is not told.
setActivated :: Window -> Bool -> GodotM ()
setActivated window activated = case windowKind window of
  KindToplevel toplevel -> toplevelSetActivated toplevel activated
  KindXwayland xsurface -> xwaylandSurfaceActivate xsurface activated
  KindPopup _ -> pure ()
  KindLayer _ -> pure ()
  KindSubsurface _ -> pure ()
  KindDragIcon -> pure ()
  KindInputPopup _ _ -> pure ()

-- | Whether a window follows the head of the player, like the visor of a helmet,
-- though a little behind it: the layer surfaces of the layers which the
-- configuration names do, and the rest stays where it was put.
followsHead :: Server -> Window -> GodotM Bool
followsHead w window = case windowKind window of
  KindLayer layer -> do
    now <- getLive w
    liveFollows now <$> layerSurfaceLayer layer
  KindToplevel _ -> pure False
  KindPopup _ -> pure False
  KindSubsurface _ -> pure False
  KindDragIcon -> pure False
  KindXwayland _ -> pure False
  KindInputPopup _ _ -> pure False

-- | Whether the window is one of a client which the player moves and scales: a window of the
-- xdg shell, or a window of an X11 client which the window manager manages, not one which it
-- leaves alone (a menu), which its client puts.
isManaged :: Window -> GodotM Bool
isManaged window = case windowKind window of
  KindToplevel _ -> pure True
  KindXwayland xsurface -> not <$> xwaylandSurfaceIsPopup xsurface
  KindPopup _ -> pure False
  KindLayer _ -> pure False
  KindSubsurface _ -> pure False
  KindDragIcon -> pure False
  KindInputPopup _ _ -> pure False

-- | The size in units of the surface which the client of a window which 'isManaged' gives it
-- now. For a window of an X11 client it is the size in the X screen, which is the same at the
-- scale of 1 which Xwayland draws at.
managedSize :: Window -> GodotM (Maybe (Int, Int))
managedSize window = case windowKind window of
  KindToplevel toplevel -> do
    Box _ _ width height <- toplevelGeometry toplevel
    pure (Just (width, height))
  KindXwayland xsurface -> do
    managed <- isManaged window
    (_, _, width, height) <- xwaylandSurfaceGeometry xsurface
    pure (if managed then Just (width, height) else Nothing)
  KindPopup _ -> pure Nothing
  KindLayer _ -> pure Nothing
  KindSubsurface _ -> pure Nothing
  KindDragIcon -> pure Nothing
  KindInputPopup _ _ -> pure Nothing

-- | Asks the client of the window to draw it at the size.
askForSize :: Window -> Int -> Int -> GodotM ()
askForSize window width height = case windowKind window of
  KindToplevel toplevel -> toplevelSetSize toplevel width height
  KindXwayland xsurface -> do
    (x, y, _, _) <- xwaylandSurfaceGeometry xsurface
    xwaylandSurfaceConfigure xsurface (x, y) (width, height)
  KindPopup _ -> pure ()
  KindLayer _ -> pure ()
  KindSubsurface _ -> pure ()
  KindDragIcon -> pure ()
  KindInputPopup _ _ -> pure ()

-- | Where the top left corner of the surface of a popup or a subsurface is, in
-- pixels from that of the surface it sits on, which is given. Nothing if it sits on nothing now.
offsetOnParent :: Maybe Window -> Window -> GodotM (Maybe (Double, Double))
offsetOnParent below window = case windowKind window of
  KindToplevel _ -> pure Nothing
  KindLayer _ -> pure Nothing
  KindDragIcon -> pure Nothing
  -- Both are placed in the coordinates of the X screen: the window is where it is from the other
  KindXwayland xsurface -> case fmap windowKind below of
    Just (KindXwayland under) -> do
      (x, y, _, _) <- xwaylandSurfaceGeometry xsurface
      (underX, underY, _, _) <- xwaylandSurfaceGeometry under
      pure (Just (fromIntegral (x - underX), fromIntegral (y - underY)))
    _ -> pure Nothing
  -- The position of a popup is worked out from its parent, which may be gone
  KindPopup popup -> popupParent popup >>= maybe (pure Nothing) (const (Just <$> popupPosition popup))
  -- Just under the cursor of the text field
  KindInputPopup _ spot -> do
    (x, y, _, height) <- readIORef spot
    pure (Just (fromIntegral x, fromIntegral (y + height)))
  KindSubsurface subsurface -> do
    (x, y) <- subsurfacePosition subsurface
    pure (Just (fromIntegral x, fromIntegral y))

-- | Tells the client of a layer surface how large it is: as large as it asks for,
-- and as large as the output in a direction in which it asks for 0. A surface which
-- follows the head is as wide as its view in the width, not as the output.
configureLayer :: Server -> Ptr LayerSurface -> GodotM ()
configureLayer w layer = do
  asked <- layerSurfaceDesiredSize layer
  now <- getLive w
  follows <- liveFollows now <$> layerSurfaceLayer layer
  let wide = if follows then viewWidth (liveWidthAngle now) else outputWidth
      (width, height) = layerSize (wide, outputHeight) asked
  layerSurfaceConfigure layer width height

-- | Whether the commit of the window is its first one, which the compositor answers with a
-- configure event.
isInitialCommit :: Window -> GodotM Bool
isInitialCommit window = case windowKind window of
  KindToplevel toplevel -> toplevelInitialCommit toplevel
  KindPopup popup -> popupInitialCommit popup
  KindLayer layer -> layerSurfaceInitialCommit layer
  KindSubsurface _ -> pure False
  KindDragIcon -> pure False
  KindXwayland _ -> pure False
  KindInputPopup _ _ -> pure False

-- | Answers the first commit of a window. For a window, 0 by 0 lets the client choose its size,
-- unless the configuration names the size which a window starts with.
answerInitialCommit :: Server -> Window -> GodotM ()
answerInitialCommit w window = case windowKind window of
  KindToplevel toplevel -> getLive w >>= \now -> uncurry (toplevelSetSize toplevel) (initialSize (liveWindowSize now))
  KindPopup popup -> popupScheduleConfigure popup
  KindLayer layer -> configureLayer w layer
  KindSubsurface _ -> pure ()
  KindDragIcon -> pure ()
  KindXwayland _ -> pure ()
  KindInputPopup _ _ -> pure ()

-- | Answers a commit which is not the first one. A layer surface which asks for another size is
-- told what it gets.
answerCommit :: Server -> Window -> GodotM ()
answerCommit w window = case windowKind window of
  KindLayer layer -> layerSurfaceSizeChanged layer >>= \changed -> when changed (configureLayer w layer)
  KindToplevel _ -> pure ()
  KindPopup _ -> pure ()
  KindSubsurface _ -> pure ()
  KindDragIcon -> pure ()
  KindXwayland _ -> pure ()
  KindInputPopup _ _ -> pure ()

-- | Asks the client of the window to close it. A popup, a subsurface and the icon of a drag have
-- nothing to close.
closeWindow :: Window -> GodotM ()
closeWindow window = case windowKind window of
  KindToplevel toplevel -> toplevelSendClose toplevel
  KindLayer layer -> layerSurfaceClose layer
  KindXwayland xsurface -> xwaylandSurfaceClose xsurface
  KindPopup _ -> pure ()
  KindSubsurface _ -> pure ()
  KindDragIcon -> pure ()
  KindInputPopup _ _ -> pure ()
