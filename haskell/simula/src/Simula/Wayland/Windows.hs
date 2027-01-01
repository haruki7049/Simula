-- | The life of a window: it is made when its client makes a surface of one of the kinds, it
-- commits, is mapped and put in the room, is unmapped, and is destroyed. What each kind does
-- is in "Simula.Wayland.Kinds".
module Simula.Wayland.Windows
  ( newToplevel,
    newLayerSurface,
    newInputPopup,
    newDragIcon,
    newXwaylandSurface,
    onDestroy,
  )
where

import Control.Monad
  ( forM,
    forM_,
    join,
    unless,
    void,
    when,
    (>=>),
  )
import Data.Maybe (fromMaybe, isJust, isNothing)
import Foreign.Ptr
  ( Ptr,
  )
import Godot.ClassTypes
  ( asMaterial,
    asMesh,
    asNode3D,
  )
import Godot.Classes.G (geometryInstance3DSetMaterialOverride)
import Godot.Classes.M (materialSetRenderPriority, meshInstance3DSetMesh, newMeshInstance3D)
import Godot.Classes.N
  ( newNode3D,
    node3DSetPosition,
    node3DSetRotation,
    node3DSetScale,
    node3DSetVisible,
    nodeAddChild,
    nodeQueueFree,
    nodeSetName,
  )
import Godot.Classes.Q (newQuadMesh)
import Godot.Core
  ( GodotM,
    Vector3 (..),
  )
import Godot.Enums.N (NodeInternalMode (..))
import Simula.Wayland.Focus (focusWindow)
import Simula.Wayland.Hooks (hook, unhook)
import Simula.Wayland.InputMethod qualified as IME
import Simula.Wayland.Kinds
  ( answerCommit,
    answerInitialCommit,
    followsHead,
    isInitialCommit,
    isManaged,
    wantsFocus,
  )
import Simula.Wayland.Placement
  ( headTarget,
    placeDragIcon,
    placeInFront,
  )
import Simula.Wayland.Present
  ( addDamage,
  )
import Simula.Wayland.Presenting
  ( dropView,
    releaseBuffer,
    surfaceUnitsOf,
  )
import Simula.Wayland.Stack
  ( focusAfter,
    layerOf,
  )
import Simula.Wayland.Types
  ( Kind (..),
    Live (..),
    Server (..),
    Shown (..),
    State (..),
    View (..),
    Window (..),
    WindowId,
    findWindow,
    getLive,
    isDragIcon,
    modifyState,
    modifyWindow,
    newWindow,
    newWindowMaterial,
    on,
    readState,
    readWindowCode,
    say,
    takeFromWindow,
    windowOfXwayland,
    withWindow,
  )
import UnliftIO.IORef
  ( atomicModifyIORef',
    modifyIORef',
    readIORef,
  )
import Wlroots.Buffer
  ( bufferLock,
    bufferUnlock,
    closeFenceFd,
    surfaceBuffer,
    surfaceDamage,
    surfaceTakeKept,
  )
import Wlroots.Compositor
  ( Subsurface,
    Surface,
    subsurfaceDestroy,
    subsurfaceSurface,
    surfaceCommit,
    surfaceDestroy,
    surfaceMap,
    surfaceMapBuffered,
    surfaceMapped,
    surfaceNewSubsurface,
    surfaceScale,
    surfaceUnmap,
  )
import Wlroots.InputMethod (InputPopup, inputPopupDestroy, inputPopupSurface)
import Wlroots.LayerShell
  ( LayerSurface,
    layerSurfaceAnchors,
    layerSurfaceDestroy,
    layerSurfaceLayer,
    layerSurfaceNamespace,
    layerSurfaceNewPopup,
    layerSurfaceSurface,
  )
import Wlroots.Seat
  ( keyboardClearFocus,
    pointerClearFocus,
  )
import Wlroots.SyncObj
  ( signalRelease,
    surfaceAcquireFence,
  )
import Wlroots.Wayland
  ( Listener,
    listen,
    unlisten,
  )
import Wlroots.XdgShell
  ( Popup,
    Toplevel,
    popupDestroy,
    popupNewPopup,
    popupSurface,
    toplevelDestroy,
    toplevelNewPopup,
    toplevelSurface,
  )
import Wlroots.Xwayland
  ( ConfigureRequest (requestPosition, requestSize, requestSurface),
    XwaylandSurface,
    configureRequest,
    xwaylandSurfaceAssociate,
    xwaylandSurfaceClass,
    xwaylandSurfaceConfigure,
    xwaylandSurfaceDestroy,
    xwaylandSurfaceDissociate,
    xwaylandSurfaceGeometry,
    xwaylandSurfaceIsPopup,
    xwaylandSurfaceOverrideRedirect,
    xwaylandSurfaceParent,
    xwaylandSurfaceRequestConfigure,
    xwaylandSurfaceSurface,
    xwaylandSurfaceTitle,
  )

-- | A number for a window which is new.
freshId :: Server -> GodotM WindowId
freshId w = atomicModifyIORef' (state w) (\s -> (s {nextId = nextId s + 1}, nextId s))

-- | What every kind of window hears of its surface: the commits, the map and
-- the unmap, and the subsurfaces which clients put on it.
watchSurface :: Server -> WindowId -> Ptr Surface -> GodotM [Listener]
watchSurface w identifier surface =
  sequence
    [ on (surfaceCommit surface) (onCommit w identifier),
      on (surfaceMap surface) (onMap w identifier),
      on (surfaceUnmap surface) (onUnmap w identifier),
      surfaceNewSubsurface surface >>= \signal -> listen signal (newSubsurface w identifier)
    ]

newToplevel :: Server -> Ptr Toplevel -> GodotM ()
newToplevel w toplevel = do
  surface <- toplevelSurface toplevel
  letGoOfKept surface
  identifier <- freshId w
  common <- watchSurface w identifier surface
  gone <- on (toplevelDestroy toplevel) (onDestroy w identifier)
  popups <- toplevelNewPopup toplevel >>= \signal -> listen signal (newPopup w identifier)
  modifyState w (\s -> s {windows = windows s ++ [newWindow identifier (KindToplevel toplevel) Nothing surface (gone : popups : common)]})

-- | A client has made a surface of the layer shell: a launcher, a bar, a notification.
-- There is no screen in the room to put it at the edge of, so it is shown like a
-- window, in front of the player, as large as the client asks for.
newLayerSurface :: Server -> Ptr LayerSurface -> GodotM ()
newLayerSurface w layer = do
  surface <- layerSurfaceSurface layer
  letGoOfKept surface
  identifier <- freshId w
  common <- watchSurface w identifier surface
  gone <- on (layerSurfaceDestroy layer) (onDestroy w identifier)
  popups <- layerSurfaceNewPopup layer >>= \signal -> listen signal (newPopup w identifier)
  name <- layerSurfaceNamespace layer
  say ("[WAYLAND] A surface of the layer shell: " ++ fromMaybe "(no name)" name)
  modifyState w (\s -> s {windows = windows s ++ [newWindow identifier (KindLayer layer) Nothing surface (gone : popups : common)]})

-- | A client has opened a popup on a window (or on another popup): a menu, or a
-- tooltip. It is shown once the client has drawn it, on a quad in front of the one
-- of the window.
newPopup :: Server -> WindowId -> Ptr Popup -> GodotM ()
newPopup w parentId popup = do
  surface <- popupSurface popup
  letGoOfKept surface
  identifier <- freshId w
  common <- watchSurface w identifier surface
  gone <- on (popupDestroy popup) (onDestroy w identifier)
  nested <- popupNewPopup popup >>= \signal -> listen signal (newPopup w identifier)
  modifyState w (\s -> s {windows = windows s ++ [newWindow identifier (KindPopup popup) (Just parentId) surface (gone : nested : common)]})

-- | The input method has made a popup (the list of candidates). It sits on the window with the keyboard
-- focus, just below the cursor of the text field; without one it has nowhere to be, and is not shown.
newInputPopup :: Server -> Ptr InputPopup -> GodotM ()
newInputPopup w popup = do
  s <- readState w
  relay <- readIORef (inputMethod w)
  case (focused s, relay) of
    (Just parentId, Just found) -> do
      surface <- inputPopupSurface popup
      letGoOfKept surface
      identifier <- freshId w
      common <- watchSurface w identifier surface
      gone <- on (inputPopupDestroy popup) (onDestroy w identifier)
      modifyState w (\x -> x {windows = windows x ++ [newWindow identifier (KindInputPopup popup (IME.relaySpot found)) (Just parentId) surface (gone : common)]})
    _ -> say "[INPUT METHOD] A popup of the input method came while no window has the keyboard focus: it is not shown"

-- | A client has put a subsurface on a window, a popup or another subsurface.
newSubsurface :: Server -> WindowId -> Ptr Subsurface -> GodotM ()
newSubsurface w parentId subsurface = do
  surface <- subsurfaceSurface subsurface
  identifier <- freshId w
  common <- watchSurface w identifier surface
  gone <- on (subsurfaceDestroy subsurface) (onDestroy w identifier)
  -- It has committed already, before it was heard of: that buffer is the first one to show
  earlier <- surfaceTakeKept surface
  scale <- surfaceScale surface
  units <- surfaceUnitsOf surface
  let window = newWindow identifier (KindSubsurface subsurface) (Just parentId) surface (gone : common)
  modifyState w (\s -> s {windows = windows s ++ [window {windowBuffer = earlier, windowScale = scale, windowUnits = units, windowDirty = isJust earlier}]})

-- | The client of a drag has given a picture to show at the pointer while it goes on.
newDragIcon :: Server -> Ptr Surface -> GodotM ()
newDragIcon w surface = do
  identifier <- freshId w
  common <- watchSurface w identifier surface
  -- The client may destroy the surface before the compositor sees that the drag has ended (Firefox
  -- does, as soon as its drop is done): the listeners have to go with it, as wlroots wants no listener
  -- left on a surface which is destroyed
  gone <- on (surfaceDestroy surface) (onDestroy w identifier)
  -- It has committed already, before it was heard of: that buffer is the first one to show
  earlier <- surfaceTakeKept surface
  scale <- surfaceScale surface
  units <- surfaceUnitsOf surface
  let window = newWindow identifier KindDragIcon Nothing surface (gone : common)
  modifyState w (\s -> s {windows = windows s ++ [window {windowBuffer = earlier, windowScale = scale, windowUnits = units, windowDirty = isJust earlier}]})
  mapped <- surfaceMapped surface
  when mapped $ onMap w identifier

-- | An X11 client has made a window. It has no Wayland surface yet: it gets one when Xwayland
-- has told the compositor which surface it is (the association), and is a window of the room
-- from then on. It loses it when the surface goes (the dissociation).
newXwaylandSurface :: Server -> Ptr XwaylandSurface -> GodotM ()
newXwaylandSurface w xsurface = do
  associated <- on (xwaylandSurfaceAssociate xsurface) (associateXwayland w xsurface)
  dissociated <- on (xwaylandSurfaceDissociate xsurface) (dissociateXwayland w xsurface)
  requested <- xwaylandSurfaceRequestConfigure xsurface >>= \signal -> listen signal (configureRequest >=> answerConfigure)
  gone <- on (xwaylandSurfaceDestroy xsurface) (destroyXwayland w xsurface)
  modifyIORef' (xwaylandHooks w) (hook xsurface [associated, dissociated, requested, gone])
  -- The surface may be there already
  present <- xwaylandSurfaceSurface xsurface
  forM_ present (const (associateXwayland w xsurface))

-- | The client of an X11 window asks for a position and a size. A window which the window manager
-- leaves alone (a menu) goes where it asks; any other keeps the position it has, as the room
-- puts it where it is, and has the size it asks for.
answerConfigure :: ConfigureRequest -> GodotM ()
answerConfigure request = do
  let xsurface = requestSurface request
  popup <- xwaylandSurfaceIsPopup xsurface
  (x, y, _, _) <- xwaylandSurfaceGeometry xsurface
  xwaylandSurfaceConfigure xsurface (if popup then requestPosition request else (x, y)) (requestSize request)

-- | The X11 window has its Wayland surface: it becomes a window of the room.
associateXwayland :: Server -> Ptr XwaylandSurface -> GodotM ()
associateXwayland w xsurface = do
  found <- xwaylandSurfaceSurface xsurface
  s <- readState w
  forM_ found $ \surface -> when (isNothing (windowOfXwayland (windows s) xsurface)) $ do
    identifier <- freshId w
    common <- watchSurface w identifier surface
    below <- xwaylandParent w xsurface
    -- What it drew before it was heard of is the first thing to show
    earlier <- surfaceTakeKept surface
    scale <- surfaceScale surface
    units <- surfaceUnitsOf surface
    title <- xwaylandSurfaceTitle xsurface
    name <- xwaylandSurfaceClass xsurface
    override <- xwaylandSurfaceOverrideRedirect xsurface
    popup <- xwaylandSurfaceIsPopup xsurface
    say ("[XWAYLAND] Window " ++ show identifier ++ " is an X11 window " ++ show (fromMaybe "" name) ++ " " ++ show (fromMaybe "" title) ++ (if override then ", which the window manager leaves alone" else if popup then ", a popup by its type" else "") ++ maybe "" (\p -> ", on window " ++ show p) below)
    let window = newWindow identifier (KindXwayland xsurface) below surface common
    modifyState w (\x -> x {windows = windows x ++ [window {windowBuffer = earlier, windowScale = scale, windowUnits = units, windowDirty = isJust earlier}]})
    -- A window which the window manager manages starts at the size which the configuration names,
    -- as the window of any client does: the X server is asked for it before the window is shown. It
    -- is the size at which the zoom of the keys counts from, whatever the client then does with it.
    managed <- isManaged window
    startSize <- liveWindowSize <$> getLive w
    forM_ startSize $ \(width, height) -> when managed $ do
      (x, y, _, _) <- xwaylandSurfaceGeometry xsurface
      xwaylandSurfaceConfigure xsurface (x, y) (width, height)
      modifyWindow w identifier (\now -> now {windowBase = Just (width, height)})
      say ("[XWAYLAND] Window " ++ show identifier ++ " is asked to start at " ++ show width ++ " by " ++ show height)
    -- Xwayland maps the surface on the next commit after this, which a client with nothing more to
    -- draw does not make: what it has drawn is shown now. Mapping emits the signal which is heard.
    mapped <- surfaceMapped surface
    if mapped then onMap w identifier else void (surfaceMapBuffered surface)

-- | The window which a window of an X11 client which the window manager leaves alone (a menu,
-- a tooltip) sits on: the one it is a transient for, else the one with the keyboard focus, else
-- the latest window of an X11 client. Nothing for a window which the window manager manages,
-- which is put in front of the player.
xwaylandParent :: Server -> Ptr XwaylandSurface -> GodotM (Maybe WindowId)
xwaylandParent w xsurface = do
  popup <- xwaylandSurfaceIsPopup xsurface
  if not popup
    then pure Nothing
    else do
      s <- readState w
      transient <- xwaylandSurfaceParent xsurface
      let xwindows = [x | x <- windows s, isJust (windowShown x), KindXwayland _ <- [windowKind x]]
          byTransient = transient >>= windowOfXwayland xwindows
          byFocus = focused s >>= (`findWindow` xwindows)
      pure (windowId <$> (byTransient `orElse` byFocus `orElse` lastOf xwindows))
  where
    orElse (Just x) _ = Just x
    orElse Nothing y = y
    lastOf [] = Nothing
    lastOf xs = Just (last xs)

-- | The Wayland surface of the X11 window goes: so does its window of the room.
dissociateXwayland :: Server -> Ptr XwaylandSurface -> GodotM ()
dissociateXwayland w xsurface = do
  s <- readState w
  forM_ (windowOfXwayland (windows s) xsurface) $ \window -> onDestroy w (windowId window)

-- | The X11 window is destroyed: nothing is listened to on it any more.
destroyXwayland :: Server -> Ptr XwaylandSurface -> GodotM ()
destroyXwayland w xsurface = do
  dissociateXwayland w xsurface
  hooks <- atomicModifyIORef' (xwaylandHooks w) (unhook xsurface)
  mapM_ unlisten hooks

-- | Lets go of what was kept of a surface which is a window, or a popup, whose
-- commits are heard of from the start.
letGoOfKept :: Ptr Surface -> GodotM ()
letGoOfKept surface = surfaceTakeKept surface >>= mapM_ bufferUnlock

onCommit :: Server -> WindowId -> GodotM ()
onCommit w identifier = withWindow w identifier $ \window -> do
  initial <- isInitialCommit window
  -- The first commit has to be answered with a configure event, or the client does
  -- not get to draw
  if initial
    then answerInitialCommit w window
    else do
      answerCommit w window
      -- The images lack what the client has changed
      changed <- surfaceDamage (windowSurface window)
      forM_ changed $ \box ->
        modifyWindow w identifier $ \x ->
          x {windowView = fmap (\v -> v {viewRing = addDamage box <$> viewRing v}) (windowView x)}
      -- Hold the buffer, which wlroots lets go of after this commit
      current <- surfaceBuffer (windowSurface window)
      scale <- surfaceScale (windowSurface window)
      units <- surfaceUnitsOf (windowSurface window)
      mapM_ bufferLock current
      releaseBuffer w identifier
      -- A client which uses explicit synchronization says when it has finished drawing, and is told
      -- when the buffer has been let go of, with points of timelines, and not by the fences of the buffer
      acquire <- maybe (pure Nothing) (\buffer -> fmap (buffer,) <$> surfaceAcquireFence (windowSurface window)) current
      forM_ current (signalRelease (windowSurface window))
      older <- takeFromWindow w identifier (\x -> (x {windowAcquire = acquire}, windowAcquire x))
      forM_ (join older) (closeFenceFd . snd)
      modifyWindow w identifier (\x -> x {windowBuffer = current, windowScale = scale, windowUnits = units, windowDirty = True})

-- | The surface is ready to be shown: a window gets a quad in front of the player.
-- A popup or a subsurface gets one in front of the quad of the window it sits on,
-- which has to be shown already.
onMap :: Server -> WindowId -> GodotM ()
onMap w identifier = withWindow w identifier $ \window -> do
  s <- readState w
  let below = windowParent window
      belowShown = below >>= (`findWindow` windows s) >>= windowShown
  -- A surface on a window which is not shown has nowhere to go
  unless (isJust below && isNothing belowShown) $ do
    node <- newNode3D
    nodeSetName node ("Window" ++ show identifier)
    mesh <- newQuadMesh
    quad <- newMeshInstance3D
    meshInstance3DSetMesh quad (Just (asMesh mesh))
    nodeSetName quad "Quad"
    material <- readWindowCode w >>= newWindowMaterial
    -- The quads are see-through, so the engine draws them from the farthest to the
    -- nearest by the distance of their centers, which would put a popup behind the
    -- window it is on. Those on a window are drawn after it.
    materialSetRenderPriority (asMaterial material) (fromIntegral (layerOf [(windowId x, windowParent x) | x <- windows s] identifier))
    geometryInstance3DSetMaterialOverride quad (Just (asMaterial material))
    nodeAddChild (asNode3D node) quad False NodeInternalModeDisabled
    case belowShown of
      Just under -> do
        -- Hidden until it is known how large it is and where it goes
        node3DSetVisible node False
        nodeAddChild (shownNode under) node False NodeInternalModeDisabled
      Nothing | isDragIcon window -> do
        nodeAddChild (parent w) node False NodeInternalModeDisabled
        placeDragIcon w node
      Nothing -> do
        follows <- followsHead w window
        if follows
          then do
            -- Straight ahead, where it is kept by 'followHeads'
            (position, yaw, pitch) <- headTarget w
            node3DSetPosition node position
            node3DSetRotation node (Vector3 pitch yaw 0)
            nodeAddChild (parent w) node False NodeInternalModeDisabled
          else placeInFront w node
    -- A window starts at the scale which the configuration names; what is on it (popups
    -- and subsurfaces) is on its node, and is as large as it is
    managed <- isManaged window
    startScale <- liveWindowScale <$> getLive w
    when managed $ do
      node3DSetScale node (Vector3 startScale startScale startScale)
      when (startScale /= 1) $ say ("[WAYLAND] Window " ++ show identifier ++ " starts at a scale of " ++ show startScale)
    modifyWindow w identifier (\x -> x {windowStartScale = startScale, windowShown = Just (Shown node mesh material), windowDirty = True})
    -- Which layer a layer surface is in decides whether it follows the head
    case windowKind window of
      KindLayer layer -> do
        name <- layerSurfaceNamespace layer
        inLayer <- layerSurfaceLayer layer
        edges <- layerSurfaceAnchors layer
        say ("[WAYLAND] Window " ++ show identifier ++ " is a surface of " ++ fromMaybe "(no name)" name ++ " in the " ++ show inLayer ++ " layer, anchored to " ++ show edges)
      _ -> pure ()
    -- A popup or a subsurface does not take the keyboard from its window, and a
    -- layer surface only if it wants it
    when (isNothing below) $ do
      wants <- wantsFocus window
      when wants $ focusWindow w identifier
    -- wlroots maps what sits on a surface before it maps the surface itself, so a
    -- subsurface which was there from the start has been mapped already, and has
    -- nowhere to go until now
    sitting <- windows <$> readState w
    forM_ [x | x <- sitting, windowParent x == Just identifier, isNothing (windowShown x)] $ \child -> do
      mapped <- surfaceMapped (windowSurface child)
      when mapped $ onMap w (windowId child)

-- | The surface is no longer shown. The window may be mapped again.
onUnmap :: Server -> WindowId -> GodotM ()
onUnmap w identifier = do
  -- What sits on the window goes first: its quads are freed with the one of the window
  sitting <- windows <$> readState w
  forM_ [windowId x | x <- sitting, windowParent x == Just identifier] (onUnmap w)
  shown <- takeFromWindow w identifier (\x -> (x {windowShown = Nothing}, windowShown x))
  forM_ (join shown) (nodeQueueFree . shownNode)
  dropView w identifier
  s <- readState w
  when (hovered s == Just identifier) $ do
    modifyState w (\x -> x {hovered = Nothing})
    pointerClearFocus (seat w)
  when (focused s == Just identifier) $ do
    modifyState w (\x -> x {focused = Nothing})
    when (debugKeys w) $ say ("[DEBUG] keyboard focus: none (window " ++ show identifier ++ " is gone)")
    keyboardClearFocus (seat w)
    readIORef (inputMethod w) >>= mapM_ (`IME.relayFocus` Nothing)
    -- The window which had the focus before gets it back
    now <- readState w
    candidates <- forM [x | x <- windows now, isNothing (windowParent x)] $ \x -> do
      wants <- wantsFocus x
      pure (windowId x, isJust (windowShown x) && wants)
    mapM_ (focusWindow w) (focusAfter identifier (focusHistory now) candidates)

onDestroy :: Server -> WindowId -> GodotM ()
onDestroy w identifier = do
  onUnmap w identifier
  withWindow w identifier (mapM_ unlisten . windowListeners)
  modifyState w (\s -> s {windows = filter ((/= identifier) . windowId) (windows s)})
