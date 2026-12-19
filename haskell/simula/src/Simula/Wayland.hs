-- | The Wayland compositor of Simula: the windows of Wayland clients are shown on
-- quads in the room, and the mouse and the keyboard of the PC are handed to the
-- window they point at.
--
-- @hswlroots@ speaks the protocol. Without a renderer of wlroots, the buffers of
-- the clients stay as they are: the pixels of a client in shared memory are copied
-- into images on the GPU of Godot, and the DMA-BUFs of a client which draws with
-- a GPU are imported as images, so that Godot samples them without a copy. The
-- images are shown on the quads as @Texture2DRD@ (see "Simula.Wayland.Present").
--
-- The mouse is a ray: the position of the mouse in the mirror of the headset on
-- the PC is turned into a ray from the camera, and the first window it hits has
-- the pointer. A small ball in the room shows where the ray ends, for the player
-- who wears the headset and cannot see the mouse.
module Simula.Wayland
  ( Server,
    socketName,
    startServer,
    Live (..),
    getLive,
    reconfigure,
    stopServer,
    processServer,
    serverInput,
    closeFocused,
    toggleCapture,
    windowCount,
  )
where

import Control.Concurrent (forkIO)
import Control.Exception (IOException, try)
import Control.Monad (filterM, forM, forM_, join, unless, void, when, (>=>))
import Data.Bits (complement, shiftR, (.&.), (.|.))
import Data.ByteString qualified as B
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Either (isRight)
import Data.List (find, partition)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Word (Word32, Word64, Word8)
import Foreign.C.Error (errnoToIOError)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr, intPtrToPtr, nullPtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (RTSStats (..), getRTSStats, getRTSStatsEnabled)
import Godot.ClassTypes
  ( Camera3D,
    InputEvent,
    MeshInstance3D,
    Node3D,
    Node3DTag,
    NodeTag,
    QuadMesh,
    Shader,
    ShaderMaterial,
    Texture2DRD,
    asMaterial,
    asMesh,
    asNode3D,
    asObject,
  )
import Godot.Classes.C (camera3DProjectRayNormal, camera3DProjectRayOrigin)
import Godot.Classes.D (displayServerClipboardGet, displayServerClipboardHas, displayServerClipboardSet, displayServerGetName, displayServerSingleton, displayServerWindowGetNativeHandle)
import Godot.Classes.G (geometryInstance3DSetMaterialOverride)
import Godot.Classes.I (inputEventIsEcho, inputEventIsPressed, inputEventKeyGetKeyLabel, inputEventKeyGetKeycode, inputEventKeyGetPhysicalKeycode, inputEventKeyGetUnicode, inputSetMouseMode, inputSingleton)
import Godot.Classes.M (materialSetRenderPriority, meshInstance3DSetMesh, newMeshInstance3D)
import Godot.Classes.N
  ( newNode3D,
    node3DGetGlobalTransform,
    node3DGetPosition,
    node3DGetRotation,
    node3DGetScale,
    node3DSetGlobalPosition,
    node3DSetPosition,
    node3DSetRotation,
    node3DSetScale,
    node3DSetVisible,
    nodeAddChild,
    nodeGetTree,
    nodeGetViewport,
    nodeQueueFree,
    nodeSetName,
  )
import Godot.Classes.P (planeMeshSetSize)
import Godot.Classes.Q (newQuadMesh)
import Godot.Classes.R (renderingDeviceGetDriverResource, renderingServerGetRenderingDevice, renderingServerGetRenderingInfo, renderingServerSingleton, renderingServerViewportGetMeasuredRenderTimeCpu, renderingServerViewportGetMeasuredRenderTimeGpu, renderingServerViewportSetMeasureRenderTime)
import Godot.Classes.S
  ( newShader,
    newShaderMaterial,
    newSphereMesh,
    sceneTreeQuit,
    shaderMaterialSetShader,
    shaderMaterialSetShaderParameter,
    shaderSetCode,
    sphereMeshSetHeight,
    sphereMeshSetRadius,
  )
import Godot.Classes.T (newTexture2DRD, texture2DRDSetTextureRdRid)
import Godot.Classes.V (viewportGetViewportRid, viewportGetVisibleRect)
import Godot.Core (Basis (..), GodotM, MonadIO (..), Obj, ObjectTag, RID (..), Rect2 (..), Transform3D (..), Vector2 (..), Vector3 (..))
import Godot.Enums.D (DisplayServerHandleType (..))
import Godot.Enums.I (InputMouseMode (..))
import Godot.Enums.K (Key (..))
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Enums.R (RenderingDeviceDriverResource (..), RenderingServerRenderingInfo (..))
import Godot.Kinds.I (InputEventKind (..), inputEventKind)
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (..))
import Libinput (KeyEvent (KeyEvent), Libinput)
import Libinput qualified
import Simula.Bench (Event (..), Phase (..), Progress, advance, begin, clientCommand, currentPhase, describePhase, describeSample, describeTotals, doneLine, gridOffsets, scenario)
import Simula.Debug qualified as D
import Simula.Keybinding (Action (..), Binding, Button (..), Command (..), Direction, HoldBehavior (..), KeyRoute (..), KeyState, Scale (..), initialKeyState, routeKey)
import Simula.Launch (clientEnvironment)
import Simula.Wayland.InputMethod qualified as IME
import Simula.Wayland.Keymap (evdevKey, keyOfEvdev)
import Simula.Wayland.Perf
  ( Perf,
    Rts (Rts),
    describePerf,
    emptyPerf,
    noteFrame,
    noteImport,
    noteMemory,
    notePixelCopy,
    notePresent,
    noteRendered,
    noteRts,
    noteWindows,
    noteWork,
    perfNumbers,
    reportDue,
    restart,
  )
import Simula.Wayland.Present
  ( Imported (importedImage, importedOpaque, importedTexture),
    Presenter,
    Ring,
    Written (writtenRing),
    addDamage,
    advanceFrame,
    destroyRing,
    drainGraveyard,
    freeImported,
    importBuffer,
    newPresenter,
    newRing,
    publish,
    ringSize,
    unlockLater,
    writeRing,
  )
import Simula.Wayland.Stack
  ( PointerStep (Entered, Left', Moved),
    WheelStep (WheelStep),
    buttonCode,
    cooldownAfter,
    describeCopyReport,
    describeDmabuf,
    focusAfter,
    layerOf,
    layerOffset,
    layerSize,
    markerReach,
    nearest,
    noteCopy,
    pointerStep,
    rootOf,
    scrollOf,
    uvScale,
  )
import Simula.Wayland.Vulkan (Image (..), initVulkan, probeDmabuf, renderNode)
import Simula.Window
  ( approach,
    approachAngle,
    childCenter,
    displayScale,
    facingHead,
    followRate,
    forwardOf,
    frameOfRows,
    grabOffset,
    grabbedPose,
    headAxes,
    initialSize,
    layerDepth,
    logicalSize,
    outputPixels,
    pixelsPerMeter,
    placeAhead,
    quadSize,
    rayHit,
    requestedSize,
    scaleOfFrame,
    scaledBy,
    spawnDistance,
    spreadAngle,
    surfaceUnits,
    turnAround,
    unscaled,
    viewHeight,
    viewWidth,
  )
import System.Environment (getEnvironment)
import System.IO (hPutStrLn, stderr)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadWrite), defaultFileFlags, openFd)
import System.Posix.Types (Fd)
import System.Process (CreateProcess (..), createProcess, proc, waitForProcess)
import UnliftIO.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Wlroots.Buffer
  ( Box (Box),
    Buffer,
    CopyFailure,
    Dmabuf (dmabufHeight, dmabufWidth),
    bufferDestroy,
    bufferDmabuf,
    bufferLock,
    bufferSize,
    bufferTryCopyBgra,
    bufferUnlock,
    closeFenceFd,
    describeCopyFailure,
    dmabufFenceFd,
    dmabufReady,
    dmabufTryCopyBgra,
    linuxDmabufCreate,
    shmCreate,
    surfaceBuffer,
    surfaceDamage,
    surfaceTakeKept,
  )
import Wlroots.Compositor
  ( Subsurface,
    Surface,
    compositorCreate,
    compositorKeepBuffers,
    dataDeviceManagerCreate,
    subcompositorCreate,
    subsurfaceDestroy,
    subsurfacePosition,
    subsurfaceSurface,
    surfaceCommit,
    surfaceMap,
    surfaceMapBuffered,
    surfaceMapped,
    surfaceNewSubsurface,
    surfaceScale,
    surfaceSendFrameDone,
    surfaceSize,
    surfaceUnmap,
    viewporterCreate,
  )
import Wlroots.InputMethod (InputPopup, inputPopupDestroy, inputPopupSurface)
import Wlroots.LayerShell
  ( KeyboardInteractivity (NoKeyboard),
    Layer,
    LayerSurface,
    layerShellCreate,
    layerShellNewSurface,
    layerSurfaceAnchors,
    layerSurfaceClose,
    layerSurfaceConfigure,
    layerSurfaceDesiredSize,
    layerSurfaceDestroy,
    layerSurfaceInitialCommit,
    layerSurfaceKeyboardInteractivity,
    layerSurfaceLayer,
    layerSurfaceNamespace,
    layerSurfaceNewPopup,
    layerSurfaceSizeChanged,
    layerSurfaceSurface,
  )
import Wlroots.Output
  ( Backend,
    backendDestroy,
    backendStart,
    headlessBackendCreate,
    outputCreate,
    outputSetScale,
  )
import Wlroots.Seat
  ( Capability (HasKeyboard, HasPointer),
    DragRequest,
    Keyboard,
    ReadResult (ReadDone, ReadFailed, ReadSome, ReadWaiting),
    Seat,
    SelectionRequest,
    dragObey,
    dragRequestIcon,
    keyboardClearFocus,
    keyboardCreate,
    keyboardDestroy,
    keyboardEnter,
    keyboardKey,
    pointerClearFocus,
    pointerNotifyAxis,
    pointerNotifyButton,
    pointerNotifyEnter,
    pointerNotifyFrame,
    pointerNotifyMotion,
    seatCreate,
    seatDragging,
    seatRequestSetSelection,
    seatRequestStartDrag,
    seatSetCapabilities,
    selectionClose,
    selectionObey,
    selectionOfferText,
    selectionReadChunk,
    selectionReadText,
  )
import Wlroots.ShortcutsInhibit
  ( Shortcuts,
    shortcutsInhibit,
    shortcutsNew,
    shortcutsRelease,
  )
import Wlroots.SyncObj
  ( fenceSignalled,
    signalRelease,
    surfaceAcquireFence,
    syncobjManagerCreate,
  )
import Wlroots.Wayland
  ( Display,
    EventLoop,
    FdSource,
    Listener,
    Signal,
    addReadable,
    displayAddSocketAuto,
    displayCreate,
    displayDestroy,
    displayDestroyClients,
    displayFlushClients,
    displayGetEventLoop,
    eventLoopDispatch,
    listen,
    removeSource,
    unlisten,
  )
import Wlroots.XdgShell
  ( Popup,
    Toplevel,
    popupDestroy,
    popupInitialCommit,
    popupNewPopup,
    popupParent,
    popupPosition,
    popupScheduleConfigure,
    popupSurface,
    toplevelDestroy,
    toplevelGeometry,
    toplevelInitialCommit,
    toplevelNewPopup,
    toplevelSendClose,
    toplevelSetActivated,
    toplevelSetSize,
    toplevelSurface,
    xdgShellCreate,
    xdgShellNewToplevel,
  )
import Wlroots.Xwayland
  ( ConfigureRequest (requestPosition, requestSize, requestSurface),
    Xwayland,
    XwaylandSurface,
    configureRequest,
    xwaylandCreate,
    xwaylandDestroy,
    xwaylandDisplayName,
    xwaylandNewSurface,
    xwaylandReady,
    xwaylandSetSeat,
    xwaylandSurfaceActivate,
    xwaylandSurfaceAssociate,
    xwaylandSurfaceClass,
    xwaylandSurfaceClose,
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
    xwaylandSurfaceWantsFocus,
  )

-- State -----------------------------------------------------------------------

-- | What shows a window: the texture of its material, the size in pixels of what
-- it shows, and, for a client which draws in shared memory, the images behind it.
-- A client which hands over DMA-BUFs has no ring: its memory is the image.
data View = View
  { viewTexture :: Texture2DRD,
    -- | The size of the buffer in pixels, which is the size of the images
    viewSize :: (Int, Int),
    -- | The scale of the buffer: how many of those pixels make a unit of the surface
    -- | The size of what the view shows in units of its surface, which is what the client means
    -- by its size, and what the room and the pointer go by (see 'surfaceUnits')
    viewUnits :: (Int, Int),
    viewRing :: Maybe Ring
  }

-- | The size of what the view shows in units of its surface (see 'surfaceUnits'),
-- which is what the client means by its size, and what the room and the pointer go by.
viewLogical :: View -> (Int, Int)
viewLogical = viewUnits

type WindowId = Int

-- | The nodes which show a window while it is mapped.
data Shown = Shown
  { shownNode :: Node3D,
    shownMesh :: QuadMesh,
    shownMaterial :: ShaderMaterial
  }

-- | What a window is: a window of a client, or a surface of the layer shell (a
-- launcher, a bar, a notification), or a surface which sits on one of them: a popup
-- (a menu, a tooltip) or a subsurface. A surface which sits on another is shown on a
-- quad of its own, in front of the quad of the one it sits on.
data Kind
  = KindToplevel (Ptr Toplevel)
  | KindPopup (Ptr Popup)
  | KindLayer (Ptr LayerSurface)
  | KindSubsurface (Ptr Subsurface)
  | -- | The small picture which the client of a drag gives, to be shown at the pointer while the drag
    -- goes on. It is not a window of a client: it takes no pointer and no keyboard.
    KindDragIcon
  | -- | A window of an X11 client, which Xwayland shows as a Wayland surface. A window which the
    -- window manager leaves alone (a menu, a tooltip) sits on the window of its client, like a popup.
    KindXwayland (Ptr XwaylandSurface)
  | -- | A popup of the input method (the list of candidates), which sits just below the cursor of the
    -- text field on the window with the keyboard focus. The reference holds where the cursor is.
    KindInputPopup (Ptr InputPopup) (IORef IME.Spot)

-- | A window of a client, or a surface on one.
data Window = Window
  { windowId :: WindowId,
    windowKind :: Kind,
    -- | The window which this one sits on, if it is a popup or a subsurface
    windowParent :: Maybe WindowId,
    windowSurface :: Ptr Surface,
    windowShown :: Maybe Shown,
    windowView :: Maybe View,
    -- | The latest buffer of the client, held until it has been copied. wlroots
    -- lets go of it by itself right after the commit.
    windowBuffer :: Maybe (Ptr Buffer),
    -- | The scale of the latest buffer (see 'viewScale')
    windowScale :: Int,
    -- | The size in units of the surface which wlroots made of the latest commit, which a
    -- viewport may have set (see 'surfaceUnits'). Nothing if it told none.
    windowUnits :: Maybe (Int, Int),
    -- | The DMA-BUF which the GPU reads now, kept locked until a newer one takes its
    -- place and the frames which may still read it are over
    windowReading :: Maybe (Ptr Buffer),
    -- | The DMA-BUFs of the client which have been made images, by buffer. A client
    -- hands over the same few buffers again and again.
    windowImports :: [(Ptr Buffer, Imported, Listener)],
    -- | Whether the material ignores the alpha of the texture
    windowOpaque :: Bool,
    -- | The frames to wait before copying a DMA-BUF again, because copying the memory
    -- of a GPU through the CPU is slow and must not hold up the game
    windowCooldown :: Int,
    -- | Whether the client has committed something which is not shown yet
    windowDirty :: Bool,
    -- | The buffer whose fence is waited for, so that it can be shown once the client has finished
    -- drawing on it, and not be let go of when a newer one comes (see 'awaitFence')
    windowFence :: Maybe Fence,
    -- | A buffer whose fence has finished, which is shown before any newer one, and which is
    -- locked until it is
    windowReady :: Maybe (Ptr Buffer),
    -- | The acquire point of the latest buffer, if its client uses explicit synchronization, as a sync
    -- file (see 'Wlroots.SyncObj.surfaceAcquireFence'): the buffer it is of, and the descriptor
    windowAcquire :: Maybe (Ptr Buffer, Int),
    -- | How many copies of pixels in a row have failed, for the log
    windowCopyFailures :: Int,
    -- | Whether a window which follows the head has been put in its place yet. It
    -- is put there at once the first time, and then moves toward it.
    windowSettled :: Bool,
    -- | The size of the window of a client at the start, in pixels, which the zoom is
    -- counted from. Not known until the client has said.
    windowBase :: Maybe (Int, Int),
    -- | How much larger than at the start the client is asked to draw its window
    windowZoom :: Float,
    -- | The scale which the configuration named when the window was made, which it is shown
    -- at with the zoom: a configuration which is read again does not change it
    windowStartScale :: Float,
    windowListeners :: [Listener]
  }

-- | A fence which the event loop watches: the buffer it is of, which is locked while it is
-- waited for, the descriptor of the fence, and the source on the event loop.
data Fence = Fence (Ptr Buffer) Int FdSource

-- | A window which the pointer holds, to move it.
data Grab = Grab
  { grabWindow :: WindowId,
    -- | How far from the camera, along the ray of the pointer, the point which is held is
    grabDistance :: Float,
    -- | Where the center of the window is, seen from that point: to its right, and
    -- upward, in meters
    grabCenter :: (Float, Float)
  }

-- | A window which has not been shown yet.
newWindow :: WindowId -> Kind -> Maybe WindowId -> Ptr Surface -> [Listener] -> Window
newWindow identifier kind parentId surface =
  Window identifier kind parentId surface Nothing Nothing Nothing 1 Nothing Nothing [] False 0 False Nothing Nothing Nothing 0 False Nothing 1 1

-- | What changes while the compositor runs.
data State = State
  { shellListener :: Maybe Listener,
    layerShellListener :: Maybe Listener,
    -- | Obeys the clients which copy
    selectionListener :: Maybe Listener,
    -- | Starts the drags which clients ask for
    dragListener :: Maybe Listener,
    -- | The windows, the oldest first
    windows :: [Window],
    nextId :: WindowId,
    -- | The window with the keyboard focus
    focused :: Maybe WindowId,
    -- | The windows which have had it, the latest first
    focusHistory :: [WindowId],
    -- | The window with the pointer
    hovered :: Maybe WindowId,
    -- | Milliseconds since the node was ready
    clock :: Word32,
    -- | Whether the GPU of Godot has taken the DMA-BUFs so far. When it has not,
    -- they are copied through the CPU.
    importWorks :: Bool,
    -- | Whether the mouse is captured, so that it can be used with the window of the
    -- game out of sight
    captured :: Bool,
    -- | The modifiers which are held, and the keys of the compositor which are down
    keyState :: KeyState,
    -- | The window which the pointer holds, to move it
    grab :: Maybe Grab,
    -- | The buttons of the pointer which are down
    heldButtons :: Set Button,
    -- | Where in the window under it the pointer was when the client heard of it last,
    -- in pixels, so that a client is told of a move and not of every frame
    pointerAt :: (Double, Double),
    -- | The text which a client is writing for a copy which is on its way to the PC: the pipe
    -- it is read from, and what has been read, the last chunk first
    copying :: Maybe (CInt, [B.ByteString]),
    -- | The text which the PC and the clients have in common since the last copy of either, so
    -- that a copy is not carried back to where it came from
    sharedText :: Text,
    -- | Milliseconds of the clock at which the clipboard of the PC is looked at next
    nextHostLook :: Word32,
    -- | What is listened to on every window of an X11 client, from the moment it is heard of
    -- (it has no Wayland surface to make a window of until it is associated with one)
    xwaylandHooks :: [(Ptr XwaylandSurface, [Listener])],
    -- | Hears of the windows of the X11 clients, and of the X server being ready
    xwaylandListeners :: [Listener],
    -- | What the debugging entry @button@ has yet to do: the milliseconds after 'scriptBase' at which
    -- the left button is pressed (True) or let go of (False), the first first
    scriptedButton :: [(Word32, Bool)],
    -- | The milliseconds of the clock at which the pointer first entered a window, which the times of
    -- 'scriptedButton' are counted from
    scriptBase :: Maybe Word32,
    -- | Whether a drag was going on when the pointer was last looked at
    dragging :: Bool
  }

-- | What the configuration says which the compositor takes again when the file is read again.
data Live = Live
  { -- | The directory which the programs which are started begin in
    liveDirectory :: FilePath,
    -- | What the keys of the compositor do while the mouse is captured
    liveBindings :: [Binding],
    -- | Whether the surfaces of a layer of the layer shell follow the head
    liveFollows :: Layer -> Bool,
    -- | The angle in degrees from the center of the view to its top and its bottom
    liveAngle :: Float,
    -- | The angle in degrees from the center of the view to its left side and its right side
    liveWidthAngle :: Float,
    -- | What the keys which hold a button of the pointer, or a window, do
    liveHolding :: HoldBehavior,
    -- | The size which a window starts with, if the configuration names one (see 'initialSize')
    liveWindowSize :: Maybe (Int, Int),
    -- | How many times larger than its size a window is shown, from the start. A window which is
    -- shown keeps the one it started with ('windowStartScale').
    liveWindowScale :: Float
  }

-- | What the compositor holds now of what can change.
getLive :: Server -> GodotM Live
getLive = liftIO . readIORef . live

-- | Takes new values for what can change while the compositor runs. The windows which are shown
-- keep the scale they started with; the rest is taken from the next time it is used.
reconfigure :: Server -> Live -> GodotM ()
reconfigure w = liftIO . writeIORef (live w)

-- | The compositor of one node.
data Server = Server
  { parent :: Obj (ObjectTag (NodeTag (Node3DTag ()))),
    camera :: Camera3D,
    -- | The ball where the ray of the mouse ends
    marker :: MeshInstance3D,
    -- | The code of the shader which every window uses
    windowCode :: Shader,
    presenter :: Presenter,
    display :: Ptr Display,
    loop :: Ptr EventLoop,
    seat :: Ptr Seat,
    keyboard :: Ptr Keyboard,
    -- | Whether DMA-BUFs are always copied (dmabuf=copy in SIMULA_DEBUG), which is a way to
    -- find out whether the import is at fault
    copyOnly :: Bool,
    backend :: Ptr Backend,
    -- | The name of the socket of the display, which clients are pointed to
    socketName :: Maybe String,
    -- | What the configuration says which can change while the compositor runs (see 'reconfigure')
    live :: IORef Live,
    -- | What keeps the compositor under the game from taking the keys while the mouse
    -- is captured: the inhibitor, and the surface of the window of the game. Absent
    -- when the game does not run on Wayland, or the compositor cannot do it.
    shortcuts :: Maybe (Ptr Shortcuts, Ptr ()),
    -- | Whether the log tells of every key which the engine hands over (keys in SIMULA_DEBUG),
    -- to find out what a keyboard or an input method makes of the keys
    debugKeys :: Bool,
    -- | What the compositor costs, counted for the log (perf in SIMULA_DEBUG). Nothing
    -- when it is off, which costs nothing.
    perf :: Maybe (IORef Perf),
    -- | Where the measurement which runs by itself is (bench in SIMULA_DEBUG, see "Simula.Bench").
    -- Nothing when it is off.
    bench :: Maybe (IORef Progress),
    -- | The scale of the output, for the log
    outputScaleOf :: Int,
    -- | The keyboards of the seat, read with libinput. Only on the headless display server,
    -- which hears of no key from the engine; Nothing elsewhere, or when no seat could be opened.
    deviceKeys :: IORef (Maybe (Ptr Libinput)),
    -- | The X server and the window manager of the X11 clients. Nothing when the configuration
    -- turns them off, or they could not be made.
    xwayland :: Maybe (Ptr Xwayland),
    -- | What @DISPLAY@ is for the clients which are started, if there is an X server
    xwaylandDisplay :: Maybe String,
    -- | What ties the clients with text fields to the input method (see "Simula.Wayland.InputMethod").
    -- Made once the server is, as it makes windows of the popups of the input method.
    inputMethod :: IORef (Maybe IME.Relay),
    state :: IORef State
  }

readState :: (MonadIO m) => Server -> m State
readState = readIORef . state

modifyState :: (MonadIO m) => Server -> (State -> State) -> m ()
modifyState w = modifyIORef' (state w)

findWindow :: WindowId -> [Window] -> Maybe Window
findWindow identifier = find ((== identifier) . windowId)

-- | Runs the action with the window as it is now, if it still exists.
withWindow :: (MonadIO m) => Server -> WindowId -> (Window -> m ()) -> m ()
withWindow w identifier action = readState w >>= mapM_ action . findWindow identifier . windows

modifyWindow :: (MonadIO m) => Server -> WindowId -> (Window -> Window) -> m ()
modifyWindow w identifier f = modifyState w $ \s ->
  s {windows = [if windowId window == identifier then f window else window | window <- windows s]}

-- | Changes the window and returns what the change yields from the window as it
-- was. Nothing if the window is gone.
takeFromWindow :: (MonadIO m) => Server -> WindowId -> (Window -> (Window, a)) -> m (Maybe a)
takeFromWindow w identifier f = atomicModifyIORef' (state w) $ \s ->
  case findWindow identifier (windows s) of
    Nothing -> (s, Nothing)
    Just window ->
      let (changed, result) = f window
       in (s {windows = [if windowId other == identifier then changed else other | other <- windows s]}, Just result)

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []

readWindowCode :: Server -> GodotM Shader
readWindowCode = pure . windowCode

-- | The number of the windows of clients which are shown. The popups and the
-- subsurfaces on them are not counted.
windowCount :: Server -> GodotM Int
windowCount w = length . filter (\x -> isJust (windowShown x) && isNothing (windowParent x)) . windows <$> readState w

-- Life cycle ------------------------------------------------------------------

-- | The size in units of the output, which tells the clients how large the screen
-- is. Nothing is drawn on it. Its size in pixels is that many more by the scale of
-- the output (see 'outputPixels'), so that the units, which what is put in the room
-- goes by, are the same whatever the scale is.
outputWidth, outputHeight :: Int
outputWidth = 1920
outputHeight = 1080

-- | The device of the GPU which Godot renders with. The images of the windows are
-- made on it, so the renderer has to be one which uses it (Forward+ or Mobile).
-- Nothing if Godot has none, as in a run without a window.
presenterOf :: D.Debug -> GodotM (Maybe Presenter)
presenterOf options = do
  server <- renderingServerSingleton
  found <- renderingServerGetRenderingDevice server
  case found of
    Nothing -> pure Nothing
    Just device -> do
      let handle index = intPtrToPtr . fromIntegral <$> renderingDeviceGetDriverResource device index (RID 0) 0
      vkDevice <- handle RenderingDeviceDriverResourceVulkanDevice
      vkPhysical <- handle RenderingDeviceDriverResourceVulkanPhysicalDevice
      vkInstance <- handle RenderingDeviceDriverResourceVulkanInstance
      failure <- initVulkan (D.debugDeviceMemory options) vkInstance vkPhysical vkDevice
      case failure of
        Just code -> do
          say ("[WAYLAND] Vulkan could not be set up (code " ++ show code ++ ")")
          pure Nothing
        Nothing -> Just <$> newPresenter (not (D.debugDirectUpload options)) device

-- | The globals of the DMA-BUFs, if the GPU takes them. Clients which draw with
-- the GPU hand over their buffers as they are then. If it does not, they draw in
-- shared memory instead. Returns whether it does.
offerDmabuf :: Ptr Display -> GodotM Bool
offerDmabuf displayPtr = do
  probe <- probeDmabuf
  node <- renderNode
  offered <- case probe of
    Right () | node /= 0 -> (/= nullPtr) <$> linuxDmabufCreate displayPtr node
    _ -> pure False
  -- Clients which draw with a GPU may then say when they have finished by a point of a timeline, which
  -- tells more than the fences of the buffer do (see "Wlroots.SyncObj")
  when (offered && node /= 0) $ do
    opened <- liftIO (try (openFd (renderNodePath node) ReadWrite defaultFileFlags {cloexec = True}) :: IO (Either IOException Fd))
    case opened of
      -- The descriptor is kept open for as long as the process runs
      Right fd -> do
        explicit <- syncobjManagerCreate displayPtr (fromIntegral fd)
        say ("[WAYLAND] Explicit synchronization is " ++ (if explicit then "offered" else "not offered (the DRM device does not take it)"))
      Left failure -> say ("[WAYLAND] Explicit synchronization is not offered (" ++ show failure ++ ")")
  unless offered $ say ("[WAYLAND] " ++ reason probe ++ "; clients draw in shared memory")
  pure (isRight probe)
  where
    reason = either (\code -> "This GPU does not take DMA-BUFs (code " ++ show code ++ ")") (const "There is no DRM render node, so DMA-BUFs are not offered")

-- | The path of the render node with the given @dev_t@: @/dev/dri/renderD@ and its minor number.
renderNodePath :: Word64 -> FilePath
renderNodePath device = "/dev/dri/renderD" ++ show ((device .&. 0xff) .|. ((device `shiftR` 12) .&. complement 0xff))

-- | The shader of the windows. The texture is that of the client, in sRGB with
-- the alpha premultiplied, and comes out as it is: it is made linear for the
-- engine, which makes it sRGB again for the screen. A window of a format without
-- alpha is opaque, whatever its unused byte holds.
windowShader :: String
windowShader =
  unlines
    [ "shader_type spatial;",
      "render_mode unshaded, cull_disabled, blend_premul_alpha;",
      "uniform sampler2D tex : filter_linear, repeat_disable;",
      "uniform vec2 uv_scale = vec2(1.0);",
      "uniform bool opaque = false;",
      "vec3 to_linear(vec3 c) {",
      "  return mix(pow((c + 0.055) / 1.055, vec3(2.4)), c / 12.92, vec3(lessThan(c, vec3(0.04045))));",
      "}",
      "void fragment() {",
      "  vec4 t = texture(tex, UV * uv_scale);",
      "  float a = opaque ? 1.0 : t.a;",
      "  vec3 straight = opaque ? t.rgb : (t.a > 0.0 ? t.rgb / t.a : vec3(0.0));",
      "  ALBEDO = to_linear(straight) * a;",
      "  ALPHA = a;",
      "}"
    ]

-- | Starts the compositor with the windows in the node. The camera gives the
-- point of view of the mouse. Nothing if there is no Vulkan device to make the
-- images on.
startServer :: Obj (ObjectTag (NodeTag (Node3DTag ()))) -> Camera3D -> Bool -> FilePath -> [Binding] -> (Layer -> Bool) -> Float -> Float -> HoldBehavior -> Int -> Maybe (Int, Int) -> Float -> Bool -> D.Debug -> GodotM (Maybe Server)
startServer object cameraNode capture directory keyBindings followed angle widthAngle holding scale windowSize windowScale withXwayland options = do
  made <- presenterOf options
  case made of
    Nothing -> do
      say "[WAYLAND] The compositor needs a Vulkan renderer (Forward+ or Mobile); it is not started"
      pure Nothing
    Just presenterValue -> Just <$> start object cameraNode capture directory keyBindings followed angle widthAngle holding scale windowSize windowScale withXwayland options presenterValue

start :: Obj (ObjectTag (NodeTag (Node3DTag ()))) -> Camera3D -> Bool -> FilePath -> [Binding] -> (Layer -> Bool) -> Float -> Float -> HoldBehavior -> Int -> Maybe (Int, Int) -> Float -> Bool -> D.Debug -> Presenter -> GodotM Server
start object cameraNode capture directory keyBindings followed angle widthAngle holding scale windowSize windowScale withXwayland options presenterValue = do
  let debugging = D.debugKeys options
      benching = D.debugBench options
      measuring = D.debugPerf options || benching
  displayPtr <- displayCreate
  -- Without a renderer the compositor keeps the buffers of the clients as they
  -- are, and the program reads them itself.
  compositor <- compositorCreate displayPtr 6 nullPtr
  -- A subsurface is heard of after it has committed its first buffer
  kept <- compositorKeepBuffers compositor
  unless kept $ say "[WAYLAND] Could not keep the buffers of surfaces; subsurfaces show only once they change"
  _ <- shmCreate displayPtr
  takesDmabuf <- offerDmabuf displayPtr
  _ <- subcompositorCreate displayPtr
  -- A client which draws with a GPU says how large what it puts on a window is with it
  _ <- viewporterCreate displayPtr
  _ <- dataDeviceManagerCreate displayPtr
  shell <- xdgShellCreate displayPtr 6
  layerShell <- layerShellCreate displayPtr 4
  seatPtr <- seatCreate displayPtr "seat0"
  seatSetCapabilities seatPtr [HasPointer, HasKeyboard]
  keyboardPtr <- keyboardCreate seatPtr
  socket <- displayAddSocketAuto displayPtr
  -- The X server, which is started when an X11 client connects to its socket
  madeXwayland <- if withXwayland then xwaylandCreate displayPtr compositor True else pure Nothing
  forM_ madeXwayland (`xwaylandSetSeat` seatPtr)
  xDisplay <- maybe (pure Nothing) xwaylandDisplayName madeXwayland
  say $ case (withXwayland, madeXwayland, xDisplay) of
    (False, _, _) -> "[XWAYLAND] _xwayland is off in the configuration: X11 clients are not served"
    (True, Nothing, _) -> "[XWAYLAND] Could not make the X server (Xwayland); X11 clients are not served"
    (True, Just _, Just name) -> "[XWAYLAND] X11 clients are served on DISPLAY=" ++ name ++ "; the X server starts when the first one connects"
    (True, Just _, Nothing) -> "[XWAYLAND] The X server has no display name; X11 clients are not served"
  loopPtr <- displayGetEventLoop displayPtr
  -- Many clients refuse to start without an output, which tells them how large the
  -- screen is.
  backendPtr <- headlessBackendCreate displayPtr
  _ <- backendStart backendPtr
  let (pixelsWide, pixelsHigh) = outputPixels scale (outputWidth, outputHeight)
  madeOutput <- outputCreate backendPtr displayPtr pixelsWide pixelsHigh
  when (isNothing madeOutput) $
    say "[WAYLAND] Could not make an output; clients which need one will not start"
  forM_ madeOutput $ \made -> do
    scaled <- outputSetScale made (fromIntegral scale)
    unless scaled $ say ("[WAYLAND] The output did not take the scale " ++ show scale)
    when (scale > 1) $ say ("[WAYLAND] The output is " ++ show pixelsWide ++ "x" ++ show pixelsHigh ++ " pixels at a scale of " ++ show scale ++ ", " ++ show outputWidth ++ "x" ++ show outputHeight ++ " units")
  when (D.debugCopyDmabuf options) $
    say "[WAYLAND] dmabuf=copy in SIMULA_DEBUG: DMA-BUFs are copied through the CPU, not imported"
  code <- newWindowCode
  ball <- newMarker
  nodeAddChild object ball False NodeInternalModeDisabled
  node3DSetVisible ball False
  held <- keepShortcutsAway
  deviceKeysRef <- openDeviceKeys >>= newIORef
  when debugging $ say "[DEBUG] keys in SIMULA_DEBUG: every key is told of in the log"
  benchRef <- if benching then Just <$> liftIO (newIORef (begin scenario)) else pure Nothing
  when benching $ say "[BENCH] bench in SIMULA_DEBUG: clients are started by themselves and measured, and the game is to be stopped when the log says done"
  perfRef <- if measuring then Just <$> liftIO (newIORef emptyPerf) else pure Nothing
  when measuring $ do
    say "[DEBUG] perf in SIMULA_DEBUG: what the compositor costs is told of in the log once a second"
    -- The engine measures how long rendering takes, on the CPU and on the GPU, when it is asked to
    viewport <- nodeGetViewport cameraNode
    case viewport of
      Nothing -> say "[DEBUG] perf: the camera has no viewport, so the time of rendering is not measured"
      Just found -> do
        rid <- viewportGetViewportRid found
        server <- renderingServerSingleton
        renderingServerViewportSetMeasureRenderTime server rid True
  let scripted = case D.debugButton options of
        Just (pressed, released) -> [(fromIntegral pressed, True), (fromIntegral released, False)]
        Nothing -> []
  stateRef <- newIORef (State Nothing Nothing Nothing Nothing [] 1 Nothing [] Nothing 0 takesDmabuf capture initialKeyState Nothing Set.empty (0, 0) Nothing T.empty 0 [] [] scripted Nothing False)
  relayRef <- newIORef Nothing
  liveRef <- newIORef (Live directory keyBindings followed angle widthAngle holding windowSize windowScale)
  let created = Server object cameraNode ball code presenterValue displayPtr loopPtr seatPtr keyboardPtr (D.debugCopyDmabuf options) backendPtr socket liveRef held debugging perfRef benchRef scale deviceKeysRef madeXwayland xDisplay relayRef stateRef
  -- The input method (fcitx5, say) is a client of the display, which serves the text fields of the others
  relay <- IME.startRelay displayPtr seatPtr keyboardPtr say (newInputPopup created)
  writeIORef relayRef (Just relay)
  signal <- xdgShellNewToplevel shell
  listener <- listen signal (newToplevel created)
  layerSignal <- layerShellNewSurface layerShell
  layerListener <- listen layerSignal (newLayerSurface created)
  -- A client which copies only offers the selection; it takes effect when the compositor
  -- obeys, and clients which have the keyboard focus are then told of it
  selectionSignal <- seatRequestSetSelection seatPtr
  selectionHeard <- listen selectionSignal (copied created)
  -- A client which starts a drag asks for it with the button it holds down
  dragSignal <- seatRequestStartDrag seatPtr
  dragHeard <- listen dragSignal (dragRequested created)
  xwaylandHeard <- case madeXwayland of
    Nothing -> pure []
    Just found -> do
      surfaces <- xwaylandNewSurface found >>= \announced -> listen announced (newXwaylandSurface created)
      ready <- on (xwaylandReady found) (say "[XWAYLAND] The X server is running")
      pure [surfaces, ready]
  modifyState created (\s -> s {shellListener = Just listener, layerShellListener = Just layerListener, selectionListener = Just selectionHeard, dragListener = Just dragHeard, xwaylandListeners = xwaylandHeard})
  setMouseMode capture
  when capture $ holdShortcuts created True
  say $ case socket of
    Just name -> "[WAYLAND] Listening on " ++ name ++ ". Run a client with WAYLAND_DISPLAY=" ++ name
    Nothing -> "[WAYLAND] Could not open a Wayland socket (is XDG_RUNTIME_DIR set?)"
  pure created

-- | The shader which every window uses.
newWindowCode :: GodotM Shader
newWindowCode = do
  code <- newShader
  shaderSetCode code windowShader
  pure code

-- | A material of its own for a window, as each sets its own parameters.
newWindowMaterial :: Shader -> GodotM ShaderMaterial
newWindowMaterial code = do
  material <- newShaderMaterial
  shaderMaterialSetShader material (Just code)
  pure material

-- | A small ball, for the end of the ray of the mouse.
newMarker :: GodotM MeshInstance3D
newMarker = do
  mesh <- newSphereMesh
  sphereMeshSetRadius mesh 0.008
  sphereMeshSetHeight mesh 0.016
  ball <- newMeshInstance3D
  meshInstance3DSetMesh ball (Just (asMesh mesh))
  nodeSetName ball "MouseMarker"
  pure ball

-- | Looks for what is needed to keep the compositor which the game runs under from
-- taking the keys and the buttons for its own shortcuts (the Super key of Hyprland,
-- say), which the keyboard and the mouse are used with here.
keepShortcutsAway :: GodotM (Maybe (Ptr Shortcuts, Ptr ()))
keepShortcutsAway = do
  server <- displayServerSingleton
  name <- displayServerGetName server
  if name /= "Wayland"
    then say ("[WAYLAND] The game runs on " ++ name ++ ", not Wayland (--display-driver wayland), so the shortcuts of the compositor under it are not kept away") >> pure Nothing
    else do
      displayHandle <- displayServerWindowGetNativeHandle server DisplayServerHandleTypeDisplayHandle 0
      surfaceHandle <- displayServerWindowGetNativeHandle server DisplayServerHandleTypeWindowHandle 0
      let display' = intPtrToPtr (fromIntegral displayHandle)
          surface = intPtrToPtr (fromIntegral surfaceHandle)
      if display' == nullPtr || surface == nullPtr
        then say "[WAYLAND] The window of the game gave no Wayland display; the shortcuts of its compositor are not kept away" >> pure Nothing
        else do
          found <- shortcutsNew display'
          if found == nullPtr
            then say "[WAYLAND] The compositor under the game has no keyboard-shortcuts-inhibit; its shortcuts are not kept away" >> pure Nothing
            else say "[WAYLAND] The compositor under the game can be kept from taking its shortcuts while the mouse is captured" >> pure (Just (found, surface))

-- | While the mouse is captured, the compositor under the game leaves its shortcuts
-- alone; it has them back when the mouse is released.
holdShortcuts :: Server -> Bool -> GodotM ()
holdShortcuts w capture = forM_ (shortcuts w) $ \(inhibitor, surface) ->
  if capture
    then do
      inForce <- shortcutsInhibit inhibitor surface
      say ("[WAYLAND] The compositor under the game is asked to leave its shortcuts alone; " ++ (if inForce then "it does" else "it will once the window has the focus"))
    else shortcutsRelease inhibitor >> say "[WAYLAND] The compositor under the game has its shortcuts back"

setMouseMode :: Bool -> GodotM ()
setMouseMode capture = do
  input <- inputSingleton
  inputSetMouseMode input (if capture then InputMouseModeCaptured else InputMouseModeVisible)

-- | Stops listening before anything is destroyed, so that nothing calls back into
-- the scene while it is being freed.
stopServer :: Server -> GodotM ()
stopServer w = do
  s <- readState w
  mapM_ unlisten (shellListener s)
  mapM_ unlisten (layerShellListener s)
  mapM_ unlisten (selectionListener s)
  mapM_ unlisten (dragListener s)
  mapM_ unlisten (xwaylandListeners s)
  readIORef (inputMethod w) >>= mapM_ IME.stopRelay
  forM_ (xwaylandHooks s) (mapM_ unlisten . snd)
  forM_ (windows s) $ \window -> do
    mapM_ unlisten (windowListeners window)
    dropView w (windowId window)
  -- The images and the locks on the buffers go once the GPU is done with them,
  -- while the buffers still have their clients
  drainGraveyard (presenter w)
  holdShortcuts w False
  -- Stops the X server, whose windows have no listeners now
  forM_ (xwayland w) xwaylandDestroy
  keyboardDestroy (keyboard w)
  readIORef (deviceKeys w) >>= mapM_ Libinput.close
  backendDestroy (backend w)
  displayDestroyClients (display w)
  displayDestroy (display w)

-- | One pass per frame: hears the clients, shows what they have drawn and lets
-- them draw the next frame.
processServer :: Double -> Server -> GodotM ()
processServer delta w = do
  notePerf w (noteFrame delta)
  ((), ms) <- measure w (processFrame delta w)
  notePerf w (noteWork ms)
  noteEngine w
  stepBench delta w
  reportPerf w

-- | What the compositor does in a frame.
processFrame :: Double -> Server -> GodotM ()
processFrame delta w = do
  modifyState w (\s -> s {clock = clock s + round (delta * 1000)})
  _ <- eventLoopDispatch (loop w) 0
  pollDeviceKeys w
  ws <- windows <$> readState w
  forM_ ws $ \window -> do
    mapped <- surfaceMapped (windowSurface window)
    when mapped $ do
      upload w (windowId window)
      -- Lets the client draw its next frame
      surfaceSendFrameDone (windowSurface window)
  -- The surfaces on windows go where their clients put them, which may change
  placed <- windows <$> readState w
  forM_ placed (placeOnParent w)
  followHeads delta w
  settleZoom w
  -- The pointer is the head, which moves without any event of the engine
  updatePointer w
  placeDragIcons w
  runScriptedButton w
  -- Frees what is due first, so that the clients hear of the buffers which are
  -- released now in the same flush
  advanceFrame (presenter w)
  displayFlushClients (display w)
  -- After the flush, which is what tells a client to write the text of its copy
  carryClipboard w

-- | Presses and lets go of the left button as the entry @button@ of @SIMULA_DEBUG@ says.
runScriptedButton :: Server -> GodotM ()
runScriptedButton w = do
  s <- readState w
  -- The times are counted from the first time the pointer is over a window
  when (isNothing (scriptBase s) && not (null (scriptedButton s)) && isJust (hovered s)) $
    modifyState w (\x -> x {scriptBase = Just (clock s)})
  now <- readState w
  case (scriptBase now, scriptedButton now) of
    (Just base, (due, pressed) : rest) | clock now >= base + due -> do
      modifyState w (\x -> x {scriptedButton = rest})
      say ("[DEBUG] The left button is " ++ (if pressed then "pressed" else "let go of"))
      sendButton w ButtonLeft pressed
      runScriptedButton w
    _ -> pure ()

-- Drag and drop ---------------------------------------------------------------------

-- | A client starts a drag. It is the pointer which carries it, so what the pointer does
-- (the windows it enters, the button it lets go of) goes on as it did; the seat tells the
-- window under the pointer what is dragged, and an X11 window is told so through the X server.
dragRequested :: Server -> Ptr DragRequest -> GodotM ()
dragRequested w request = do
  started <- dragObey (seat w) request
  say (if started then "[DRAG] A drag started" else "[DRAG] A drag was refused: its request was not made with the press of a button of the pointer")
  -- The seat took the focus from the pointer to give it to the drag, which is offered to a window
  -- when the pointer enters it: the one it is over has to be told it has
  when started $ do
    current <- readState w
    modifyState w (\x -> x {dragging = True})
    dragRequestIcon request >>= mapM_ (newDragIcon w)
    forM_ (hovered current >>= (`findWindow` windows current)) $ \window -> do
      let (x, y) = pointerAt current
      pointerNotifyEnter (seat w) (windowSurface window) x y
      pointerNotifyFrame (seat w)

-- The clipboard ---------------------------------------------------------------------

-- | The most of a copy which is carried between the clients and the PC, in bytes.
copyLimit :: Int
copyLimit = 4 * 1024 * 1024

-- | How often, in milliseconds, the clipboard of the PC is looked at for a new copy.
hostLookInterval :: Word32
hostLookInterval = 250

-- | A client copied: what it offers is what every client pastes from now on, and its text
-- (if it has any) is also carried to the clipboard of the PC.
copied :: Server -> Ptr SelectionRequest -> GodotM ()
copied w request = do
  selectionObey (seat w) request
  readNow <- copying <$> readState w
  forM_ readNow (selectionClose . fst)
  fd <- selectionReadText request
  modifyState w (\s -> s {copying = fmap (,[]) fd})

-- | Carries the text of a copy of a client to the PC once it has been written, and a copy of
-- the PC to the clients, which the next frames do bit by bit.
carryClipboard :: Server -> GodotM ()
carryClipboard w = do
  pending <- copying <$> readState w
  case pending of
    Just (fd, chunks) -> readCopy w fd chunks
    -- A copy of a client which is on its way is not to be overwritten by an older one of the PC
    Nothing -> lookAtHost w

readCopy :: Server -> CInt -> [B.ByteString] -> GodotM ()
readCopy w fd chunks = do
  result <- liftIO $ allocaBytes 65536 $ \buffer ->
    let go acc size = do
          chunk <- selectionReadChunk fd buffer 65536
          case chunk of
            ReadSome n -> do
              bytes <- B.packCStringLen (castPtr buffer, n)
              if size + n > copyLimit then pure (Left Nothing) else go (bytes : acc) (size + n)
            ReadWaiting -> pure (Left (Just acc))
            ReadDone -> pure (Right acc)
            ReadFailed -> pure (Left Nothing)
     in go chunks (sum (map B.length chunks))
  case result of
    Left (Just acc) -> modifyState w (\s -> s {copying = Just (fd, acc)})
    Left Nothing -> do
      selectionClose fd
      modifyState w (\s -> s {copying = Nothing})
      say "[CLIPBOARD] A copy of a client could not be read, or is too large; the PC does not get it"
    Right acc -> do
      selectionClose fd
      modifyState w (\s -> s {copying = Nothing})
      case decodeUtf8' (B.concat (reverse acc)) of
        Right text
          | not (T.null text) -> do
              modifyState w (\s -> s {sharedText = text})
              server <- displayServerSingleton
              displayServerClipboardSet server (T.unpack text)
        _ -> pure ()

-- | Looks at the clipboard of the PC every so often, and when it has text which the clients
-- do not have, offers it to them.
lookAtHost :: Server -> GodotM ()
lookAtHost w = do
  s <- readState w
  when (clock s >= nextHostLook s) $ do
    modifyState w (\t -> t {nextHostLook = clock s + hostLookInterval})
    server <- displayServerSingleton
    has <- displayServerClipboardHas server
    when has $ do
      text <- T.pack <$> displayServerClipboardGet server
      when (not (T.null text) && text /= sharedText s) $ do
        modifyState w (\t -> t {sharedText = text})
        let bytes = encodeUtf8 text
        worked <- liftIO (unsafeUseAsCStringLen bytes (selectionOfferText (seat w)))
        unless worked $ say "[CLIPBOARD] The copy of the PC could not be offered to the clients"

-- What it costs ---------------------------------------------------------------

-- | Runs the action, and tells how many milliseconds it took. The clock is read only
-- when the costs are counted.
measure :: Server -> GodotM a -> GodotM (a, Double)
measure w action = case perf w of
  Nothing -> (,0) <$> action
  Just _ -> do
    began <- liftIO getMonotonicTimeNSec
    result <- action
    end <- liftIO getMonotonicTimeNSec
    pure (result, fromIntegral (end - began) / 1000000)

-- | Counts something, if the costs are counted.
notePerf :: (MonadIO m) => Server -> (Perf -> Perf) -> m ()
notePerf w note = forM_ (perf w) $ \ref -> liftIO (modifyIORef' ref note)

-- | The measurement which runs by itself: lets the seconds pass, and does what the phases ask
-- (starts a client, closes the windows, counts anew), and keeps the windows at the distance
-- of the phase in front of the head, so that it does not depend on how the head moves.
stepBench :: Double -> Server -> GodotM ()
stepBench delta w = forM_ (bench w) $ \ref -> do
  progress <- liftIO (readIORef ref)
  let (progress', events) = advance delta progress
  liftIO (writeIORef ref progress')
  forM_ events $ \case
    Began phase -> do
      say (describePhase phase)
      -- What the phase counts starts from nothing
      forM_ (perf w) $ \counted -> liftIO (modifyIORef' counted restart)
    CloseClients -> do
      sitting <- windows <$> readState w
      forM_ sitting $ \window -> case windowKind window of
        KindToplevel toplevel -> toplevelSendClose toplevel
        _ -> pure ()
    StartClient client -> do
      let (program, arguments) = clientCommand client
      startOnDisplay w (show client) program arguments
    Finished -> do
      totals <- liftIO rtsTotals
      unless (null totals) $ say (describeTotals (outputScaleOf w) totals)
      say doneLine
  forM_ (currentPhase progress' >>= phaseDistance) $ \distance -> do
    (Vector3 px py pz, yaw, pitch) <- headTargetAt w distance
    sitting <- windows <$> readState w
    -- The windows of a client which opens more than one are put in a grid, in the order they were opened in
    let toplevels = [(shownNode shown, windowId window) | window <- sitting, KindToplevel _ <- [windowKind window], Just shown <- [windowShown window]]
        (Vector3 rightX rightY rightZ, Vector3 upX upY upZ) = headAxes yaw pitch
    forM_ (zip toplevels (gridOffsets (length toplevels) distance)) $ \((node, _), (right, up)) -> do
      node3DSetPosition node (Vector3 (px + rightX * right + upX * up) (py + rightY * right + upY * up) (pz + rightZ * right + upZ * up))
      node3DSetRotation node (Vector3 pitch yaw 0)

-- | Asks the engine how long rendering took, and how much memory it uses.
noteEngine :: Server -> GodotM ()
noteEngine w = forM_ (perf w) $ \ref -> do
  server <- renderingServerSingleton
  found <- nodeGetViewport (camera w)
  forM_ found $ \viewport -> do
    rid <- viewportGetViewportRid viewport
    cpu <- renderingServerViewportGetMeasuredRenderTimeCpu server rid
    gpu <- renderingServerViewportGetMeasuredRenderTimeGpu server rid
    liftIO (modifyIORef' ref (noteRendered cpu gpu))
  video <- renderingServerGetRenderingInfo server RenderingServerRenderingInfoVideoMemUsed
  textures <- renderingServerGetRenderingInfo server RenderingServerRenderingInfoTextureMemUsed
  liftIO (modifyIORef' ref (noteMemory (fromIntegral video) (fromIntegral textures)))
  shown <- windowCount w
  liftIO (modifyIORef' ref (noteWindows shown))
  -- Only when the runtime system counts, which it is told to with -T (the driver of the benchmark does)
  counted <- liftIO getRTSStatsEnabled
  when counted $ do
    stats <- liftIO getRTSStats
    liftIO (modifyIORef' ref (noteRts (Rts (fromIntegral (gc_elapsed_ns stats)) (fromIntegral (gcs stats)) (fromIntegral (allocated_bytes stats)))))

-- | What the runtime system of Haskell has counted over the whole run, for the log; nothing when it
-- does not count.
rtsTotals :: IO [(String, Double)]
rtsTotals = do
  counted <- getRTSStatsEnabled
  if not counted
    then pure []
    else do
      stats <- getRTSStats
      let milliseconds ns = fromIntegral ns / 1000000
          mebibytes bytes = fromIntegral bytes / 1048576
      pure
        [ ("elapsed_ms", milliseconds (elapsed_ns stats)),
          ("mutator_ms", milliseconds (mutator_elapsed_ns stats)),
          ("gc_ms", milliseconds (gc_elapsed_ns stats)),
          ("gc_cpu_ms", milliseconds (gc_cpu_ns stats)),
          ("gcs", fromIntegral (gcs stats)),
          ("major_gcs", fromIntegral (major_gcs stats)),
          ("alloc_mib", mebibytes (allocated_bytes stats)),
          ("max_live_mib", mebibytes (max_live_bytes stats)),
          ("max_mem_mib", mebibytes (max_mem_in_use_bytes stats))
        ]

-- | Tells the log what has been counted once there is enough of it, and starts again.
reportPerf :: Server -> GodotM ()
reportPerf w = forM_ (perf w) $ \ref -> do
  counted <- liftIO (readIORef ref)
  when (reportDue counted) $ do
    say (describePerf (outputScaleOf w) counted)
    forM_ (bench w) $ \b -> do
      progress <- liftIO (readIORef b)
      forM_ (currentPhase progress) $ \phase ->
        say (describeSample (phaseName phase) (outputScaleOf w) (perfNumbers counted))
    liftIO (modifyIORef' ref restart)

-- Windows ---------------------------------------------------------------------

-- | A number for a window which is new.
freshId :: Server -> GodotM WindowId
freshId w = atomicModifyIORef' (state w) (\s -> (s {nextId = nextId s + 1}, nextId s))

-- | Listens to a signal which carries nothing.
on :: GodotM (Ptr (Signal a)) -> GodotM () -> GodotM Listener
on source action = source >>= \signal -> listen signal (\(_ :: Ptr a) -> action)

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
  -- It has committed already, before it was heard of: that buffer is the first one to show
  earlier <- surfaceTakeKept surface
  scale <- surfaceScale surface
  units <- surfaceUnitsOf surface
  let window = newWindow identifier KindDragIcon Nothing surface common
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
  modifyState w (\s -> s {xwaylandHooks = (xsurface, [associated, dissociated, requested, gone]) : xwaylandHooks s})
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

-- | The window of the room which shows the X11 window, if it has one.
windowOfXwayland :: [Window] -> Ptr XwaylandSurface -> Maybe Window
windowOfXwayland ws xsurface = find (\x -> case windowKind x of KindXwayland found -> found == xsurface; _ -> False) ws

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
  hooks <- takeFromState w (\s -> (s {xwaylandHooks = filter ((/= xsurface) . fst) (xwaylandHooks s)}, concatMap snd (filter ((== xsurface) . fst) (xwaylandHooks s))))
  mapM_ unlisten hooks
  where
    takeFromState server = atomicModifyIORef' (state server)

-- | Lets go of what was kept of a surface which is a window, or a popup, whose
-- commits are heard of from the start.
letGoOfKept :: Ptr Surface -> GodotM ()
letGoOfKept surface = surfaceTakeKept surface >>= mapM_ bufferUnlock

onCommit :: Server -> WindowId -> GodotM ()
onCommit w identifier = withWindow w identifier $ \window -> do
  initial <- case windowKind window of
    KindToplevel toplevel -> toplevelInitialCommit toplevel
    KindPopup popup -> popupInitialCommit popup
    KindLayer layer -> layerSurfaceInitialCommit layer
    KindSubsurface _ -> pure False
    KindDragIcon -> pure False
    KindXwayland _ -> pure False
    KindInputPopup _ _ -> pure False
  -- The first commit has to be answered with a configure event, or the client does
  -- not get to draw. For a window, 0 by 0 lets the client choose its size, unless the
  -- configuration names the size which a window starts with.
  if initial
    then case windowKind window of
      KindToplevel toplevel -> getLive w >>= \now -> uncurry (toplevelSetSize toplevel) (initialSize (liveWindowSize now))
      KindPopup popup -> popupScheduleConfigure popup
      KindLayer layer -> configureLayer w layer
      KindSubsurface _ -> pure ()
      KindDragIcon -> pure ()
      KindXwayland _ -> pure ()
      KindInputPopup _ _ -> pure ()
    else do
      -- A layer surface which asks for another size is told what it gets
      case windowKind window of
        KindLayer layer -> layerSurfaceSizeChanged layer >>= \changed -> when changed (configureLayer w layer)
        _ -> pure ()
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

-- | The icon of a drag is shown where the pointer is, turned to face the head.
placeDragIcon :: Server -> Node3D -> GodotM ()
placeDragIcon w node = do
  Transform3D _ point <- node3DGetGlobalTransform (marker w)
  (_, yaw, pitch) <- headTarget w
  node3DSetGlobalPosition node point
  node3DSetRotation node (Vector3 pitch yaw 0)

-- | Keeps the icons of a drag at the pointer, which moves with the head.
placeDragIcons :: Server -> GodotM ()
placeDragIcons w = do
  ws <- windows <$> readState w
  forM_ [shown | window <- ws, isDragIcon window, Just shown <- [windowShown window]] $ \shown ->
    placeDragIcon w (shownNode shown)

-- | Puts a node in front of the player, to the side of the windows which are open
-- already.
placeInFront :: Server -> Node3D -> GodotM ()
placeInFront w node = do
  open <- windowCount w
  Transform3D (Basis rowX rowY rowZ) origin <- node3DGetGlobalTransform (camera w)
  let ahead = turnAround (spreadAngle open) (forwardOf rowX rowY rowZ)
      (position, yaw) = placeAhead origin ahead spawnDistance
  node3DSetPosition node position
  node3DSetRotation node (Vector3 0 yaw 0)
  nodeAddChild (parent w) node False NodeInternalModeDisabled

-- | Where a window which follows the head would be now, and how it is turned.
headTarget :: Server -> GodotM (Vector3, Float, Float)
headTarget w = headTargetAt w spawnDistance

-- | The same at the distance in meters.
headTargetAt :: Server -> Float -> GodotM (Vector3, Float, Float)
headTargetAt w distance = do
  Transform3D (Basis rowX rowY rowZ) origin <- node3DGetGlobalTransform (camera w)
  pure (facingHead origin (forwardOf rowX rowY rowZ) distance)

-- | Moves the windows which follow the head toward their places in the view, a part
-- of the way each frame, so that the shake of the head does not reach them. A layer
-- surface goes where its anchors say (the top of the view for a bar at the top). A
-- window which has not been put in its place yet is put there at once.
followHeads :: Double -> Server -> GodotM ()
followHeads delta w = do
  ws <- windows <$> readState w
  following <- filterM (followsHead w) ws
  unless (null following) $ do
    (Vector3 tx ty tz, targetYaw, targetPitch) <- headTarget w
    let step = approach followRate (realToFrac delta)
        stepAngle = approachAngle followRate (realToFrac delta)
        -- To the right, and upward, of a window which faces the player
        (Vector3 rightX rightY rightZ, Vector3 upX upY upZ) = headAxes targetYaw targetPitch
    forM_ following $ \window -> forM_ ((,) <$> windowShown window <*> windowView window) $ \(shown, view) -> do
      edges <- case windowKind window of
        KindLayer layer -> layerSurfaceAnchors layer
        _ -> pure []
      now <- getLive w
      let (offsetX, offsetY) = layerOffset (viewWidth (liveWidthAngle now), viewHeight (liveAngle now)) (viewLogical view) edges
          (right, up) = (offsetX / pixelsPerMeter, offsetY / pixelsPerMeter)
          (goalX, goalY, goalZ) = (tx + rightX * right + upX * up, ty + rightY * right + upY * up, tz + rightZ * right + upZ * up)
          node = shownNode shown
      if windowSettled window
        then do
          Vector3 x y z <- node3DGetPosition node
          Vector3 pitch yaw _ <- node3DGetRotation node
          node3DSetPosition node (Vector3 (step x goalX) (step y goalY) (step z goalZ))
          node3DSetRotation node (Vector3 (stepAngle pitch targetPitch) (stepAngle yaw targetYaw) 0)
        else do
          node3DSetPosition node (Vector3 goalX goalY goalZ)
          node3DSetRotation node (Vector3 targetPitch targetYaw 0)
          modifyWindow w (windowId window) (\x -> x {windowSettled = True})

-- | Whether a window follows the head of the player, like the visor of a helmet,
-- though a little behind it: the layer surfaces of the layers which the
-- configuration names do, and the rest stays where it was put.
followsHead :: Server -> Window -> GodotM Bool
followsHead w window = case windowKind window of
  KindLayer layer -> do
    now <- getLive w
    liveFollows now <$> layerSurfaceLayer layer
  _ -> pure False

-- | Puts a popup or a subsurface where its client says it is, on the quad of the
-- window it sits on. It is shown once it is known how large it is.
placeOnParent :: Server -> Window -> GodotM ()
placeOnParent w window = case (windowParent window, windowShown window, windowView window) of
  (Just below, Just shown, Just view) -> do
    s <- readState w
    forM_ (findWindow below (windows s) >>= windowView) $ \underView -> do
      offset <- offsetOnParent (findWindow below (windows s)) window
      forM_ offset $ \place -> do
        let (x, y) = childCenter (viewLogical underView) place (viewLogical view) pixelsPerMeter
        node3DSetPosition (shownNode shown) (Vector3 x y layerDepth)
        node3DSetVisible (shownNode shown) True
  _ -> pure ()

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

-- | Gives the keyboard focus to the window.
focusWindow :: Server -> WindowId -> GodotM ()
focusWindow w identifier = do
  s <- readState w
  unless (focused s == Just identifier) $
    forM_ (findWindow identifier (windows s)) $ \window -> do
      forM_ (focused s >>= (`findWindow` windows s)) $ \old ->
        setActivated old False
      setActivated window True
      keyboardEnter (keyboard w) (windowSurface window)
      readIORef (inputMethod w) >>= mapM_ (`IME.relayFocus` Just (windowSurface window))
      modifyState w (\x -> x {focused = Just identifier, focusHistory = identifier : filter (/= identifier) (focusHistory x)})

-- | Whether the window takes the keyboard: a window of a client does, a layer surface
-- does if it asks for it, a window of an X11 client does unless the window manager leaves it alone
-- and its type does not say it wants it, and a popup or a subsurface never does.
wantsFocus :: Window -> GodotM Bool
wantsFocus window = case windowKind window of
  KindToplevel _ -> pure True
  KindLayer layer -> (/= NoKeyboard) <$> layerSurfaceKeyboardInteractivity layer
  KindXwayland xsurface -> xwaylandSurfaceWantsFocus xsurface
  _ -> pure False

-- | Tells the client whether its window has the focus. Only a window of a client has
-- one; a popup or a subsurface is not told.
setActivated :: Window -> Bool -> GodotM ()
setActivated window activated = case windowKind window of
  KindToplevel toplevel -> toplevelSetActivated toplevel activated
  KindXwayland xsurface -> xwaylandSurfaceActivate xsurface activated
  _ -> pure ()

-- | Gives up what the window shows: its images, the DMA-BUFs it has made images,
-- and the buffers it holds.
dropView :: Server -> WindowId -> GodotM ()
dropView w identifier = do
  dropped <- takeFromWindow w identifier $ \x ->
    (x {windowView = Nothing, windowImports = [], windowOpaque = False}, (windowView x, windowImports x))
  forM_ dropped $ \(view, imports) -> do
    -- The texture lets go of the images first, so that Godot has no views of them
    -- left to free when they are freed
    forM_ view $ \shown -> texture2DRDSetTextureRdRid (viewTexture shown) (RID 0)
    mapM_ (destroyRing (presenter w)) (view >>= viewRing)
    forgetImports w imports
  releaseBuffer w identifier
  releaseReading w identifier
  releaseFence w identifier

-- | Stops waiting for the fence of the window, and lets go of the buffers which were kept for it.
releaseFence :: (MonadIO m) => Server -> WindowId -> m ()
releaseFence w identifier = do
  held <- takeFromWindow w identifier (\x -> (x {windowFence = Nothing, windowReady = Nothing, windowAcquire = Nothing}, (windowFence x, windowReady x, windowAcquire x)))
  forM_ held $ \(fence, ready, acquire) -> do
    forM_ acquire (closeFenceFd . snd)
    forM_ fence $ \(Fence buffer fd source) -> removeSource source >> closeFenceFd fd >> bufferUnlock buffer
    forM_ ready bufferUnlock

forgetImports :: (MonadIO m) => Server -> [(Ptr Buffer, Imported, Listener)] -> m ()
forgetImports w imports = forM_ imports $ \(_, imported, listener) -> do
  unlisten listener
  freeImported (presenter w) imported

-- | Lets go of the buffer which the window holds, so that the client may draw on
-- it again.
releaseBuffer :: (MonadIO m) => Server -> WindowId -> m ()
releaseBuffer w identifier = do
  held <- takeFromWindow w identifier (\x -> (x {windowBuffer = Nothing}, windowBuffer x))
  mapM_ (mapM_ bufferUnlock) held

-- | Lets go of the DMA-BUF which the GPU reads, once Godot cannot be reading it
-- any more.
releaseReading :: (MonadIO m) => Server -> WindowId -> m ()
releaseReading w identifier = do
  reading <- takeFromWindow w identifier (\x -> (x {windowReading = Nothing}, windowReading x))
  mapM_ (mapM_ (unlockLater (presenter w))) reading

-- | Shows what the client has committed. A buffer whose fence has finished while it was waited for
-- (see 'awaitFence') is shown first, even if the client has committed a newer one since: the newer
-- one is the same kind of frame, still being drawn.
upload :: Server -> WindowId -> GodotM ()
upload w identifier = withWindow w identifier $ \window ->
  case (windowDirty window, windowShown window, windowBuffer window) of
    (True, Just shown, Just newest) -> do
      let current = fromMaybe newest (windowReady window)
      attributes <- bufferDmabuf current
      (done, ms) <- measure w $ case attributes of
        Just dmabuf -> presentDmabuf w identifier shown current dmabuf (isJust (windowReady window))
        Nothing -> presentShared w identifier shown current "shared memory buffer" (bufferTryCopyBgra current) >> pure True
      -- A frame which cannot be shown yet is tried again with the next one
      when done $ do
        notePerf w (notePresent ms)
        forM_ (windowReady window) $ \ready -> do
          -- The lock which the buffer was waited with passes to the GPU when it was imported, and
          -- is let go of otherwise
          now <- readState w
          let reading = findWindow identifier (windows now) >>= windowReading
          when (reading /= Just ready) (bufferUnlock ready)
          modifyWindow w identifier (\x -> x {windowReady = Nothing})
        if maybe True (== newest) (windowReady window)
          then modifyWindow w identifier (\x -> x {windowDirty = False})
          else -- The newer buffer is still to be shown, so its fence is waited for now, and not in the next frame
            bufferDmabuf newest >>= mapM_ (\dmabuf -> takeAcquire w identifier newest >>= awaitFence w identifier newest dmabuf)
    _ -> forM_ (windowReady window) $ \ready -> do
      -- Nothing is to be shown any more (the window is not, or what was waited for was shown)
      bufferUnlock ready
      modifyWindow w identifier (\x -> x {windowReady = Nothing})

-- | What the window shows now, if anything.
viewOf :: (MonadIO m) => Server -> WindowId -> m (Maybe View)
viewOf w identifier = do
  s <- readState w
  pure (findWindow identifier (windows s) >>= windowView)

-- | The size in units which wlroots made of the latest commit of the surface, if it tells one.
surfaceUnitsOf :: (MonadIO m) => Ptr Surface -> m (Maybe (Int, Int))
surfaceUnitsOf surface = do
  (width, height) <- surfaceSize surface
  pure (if width >= 1 && height >= 1 then Just (width, height) else Nothing)

-- | The size in units of the surface of the window, whatever the commit made it: the size of the
-- buffer divided by its scale, or the size a viewport gives. Worked out from the buffer given if
-- wlroots told none.
unitsOf :: (MonadIO m) => Server -> WindowId -> (Int, Int) -> Int -> m (Int, Int)
unitsOf w identifier size scale = do
  s <- readState w
  pure (surfaceUnits (findWindow identifier (windows s) >>= windowUnits) scale size)

-- | The scale of the latest buffer of the window (see 'viewScale'), 1 for a window
-- which is not known.
scaleOf :: (MonadIO m) => Server -> WindowId -> m Int
scaleOf w identifier = do
  s <- readState w
  pure (maybe 1 windowScale (findWindow identifier (windows s)))

-- | What the view has to be made again when it changes: the size of the buffer and
-- its scale.
viewShape :: View -> ((Int, Int), (Int, Int))
viewShape view = (viewSize view, viewUnits view)

-- | For the log: the size in units a client gave a surface with a viewport, when it is not what its
-- buffer and the scale of it make.
describeUnits :: (Int, Int) -> Int -> (Int, Int) -> String
describeUnits size scale units
  | units == logicalSize scale size = ""
  | otherwise = ", " ++ show (fst units) ++ "x" ++ show (snd units) ++ " units as the client says"

-- | For the log: the scale of a buffer, if it is not 1.
describeScale :: Int -> String
describeScale scale
  | scale > 1 = " at a scale of " ++ show scale
  | otherwise = ""

-- | The texture of the view, or a new one for the material, made when it first
-- shows something.
textureOf :: Maybe View -> Shown -> GodotM Texture2DRD
textureOf view shown = case view of
  Just current -> pure (viewTexture current)
  Nothing -> do
    created <- newTexture2DRD
    shaderMaterialSetShaderParameter (shownMaterial shown) "tex" (VariantObject (Just (asObject created)))
    pure created

-- | Makes the quad as large as the window, in meters, and the material show the
-- first pixels of its texture, as many as the buffer has. The window is as large as
-- its size in units of the surface says (see 'logicalSize'), so a buffer with more
-- pixels per unit is sharper and not larger. The texture of a DMA-BUF may be wider
-- than the buffer.
showRegion :: Shown -> (Int, Int) -> (Int, Int) -> Int -> GodotM ()
showRegion shown (width, _) (unitsWide, unitsHigh) allocatedWidth = do
  let (meterWidth, meterHeight) = quadSize unitsWide unitsHigh pixelsPerMeter
  planeMeshSetSize (shownMesh shown) (Vector2 meterWidth meterHeight)
  shaderMaterialSetShaderParameter
    (shownMaterial shown)
    "uv_scale"
    (VariantVector2 (Vector2 (uvScale width allocatedWidth) 1))

-- | Shows a buffer whose pixels the CPU copies, given the copy: its damaged box
-- goes into the next image of the ring. That is a buffer in shared memory, or a
-- DMA-BUF which is not imported. The log says what the buffer is, and why a copy
-- which fails does (see 'noteCopyResult').
presentShared :: Server -> WindowId -> Shown -> Ptr Buffer -> String -> (Ptr Word8 -> Int -> Box -> GodotM (Either CopyFailure ())) -> GodotM ()
presentShared w identifier shown current what copy = do
  size@(width, height) <- bufferSize current
  scale <- scaleOf w identifier
  units <- unitsOf w identifier size scale
  old <- viewOf w identifier
  ring <- case old >>= viewRing of
    Just existing | ringSize existing == size -> pure (Just existing)
    stale -> do
      mapM_ (destroyRing (presenter w)) stale
      newRing (presenter w) width height
  texture <- textureOf old shown
  when (fmap viewShape old /= Just (size, units) || isNothing (old >>= viewRing)) $
    showRegion shown size units width
  when (isNothing old) $ say ("[WAYLAND] Window " ++ show identifier ++ ": " ++ show width ++ "x" ++ show height ++ " pixels in shared memory" ++ describeScale scale ++ describeUnits size scale units)
  -- Pixels in shared memory are copied with an alpha of their own
  setOpaque w identifier shown False
  written <- maybe (pure Nothing) (`writeRing` copyAndNote size) ring
  shown' <- maybe (pure Nothing) (publish (presenter w)) written
  forM_ shown' (texture2DRDSetTextureRdRid texture)
  modifyWindow w identifier (\x -> x {windowView = Just (View texture size units (maybe ring (Just . writtenRing) written))})
  -- The pixels are in the image, so the client may have its buffer back
  releaseBuffer w identifier
  releaseReading w identifier
  where
    -- Copies, and tells the log how it went
    copyAndNote size destination stride box@(Box _ _ boxWidth boxHeight) = do
      (result, ms) <- measure w (copy destination stride box)
      when (isRight result) $ notePerf w (notePixelCopy ms (boxWidth * boxHeight * 4))
      noteCopyResult w identifier what size result
      pure (isRight result)

-- | Tells the log how a copy of pixels went, in a way which keeps a window which fails with
-- every frame from filling it: see 'noteCopy'. A window whose copies fail is never
-- silent, as it shows nothing.
noteCopyResult :: Server -> WindowId -> String -> (Int, Int) -> Either CopyFailure () -> GodotM ()
noteCopyResult w identifier what size result = do
  before <- maybe 0 windowCopyFailures . findWindow identifier . windows <$> readState w
  let (after, report) = noteCopy before (isRight result)
  modifyWindow w identifier (\x -> x {windowCopyFailures = after})
  mapM_ (say . ("[WAYLAND] " ++)) (describeCopyReport identifier what size (either describeCopyFailure (const "") result) report)

-- | Shows a DMA-BUF: the GPU reads the memory of the client, which is kept
-- locked while it does. If the GPU of Godot cannot take the buffer, or the import
-- is switched off, the pixels are copied through the CPU instead. Returns False
-- when the client has not finished drawing, so that the frame has to wait. A buffer which has been
-- waited for ('awaitFence') is not asked again.
presentDmabuf :: Server -> WindowId -> Shown -> Ptr Buffer -> Dmabuf -> Bool -> GodotM Bool
presentDmabuf w identifier shown current attributes awaited = do
  working <- importWorks <$> readState w
  -- A client which draws with a GPU commits before the GPU is done. Showing the
  -- buffer then would show a frame which is half drawn.
  explicit <- takeAcquire w identifier current
  finished <- case (awaited, explicit) of
    (True, found) -> mapM_ closeFenceFd found >> pure True
    (False, Just fd) -> do
      signalled <- fenceSignalled fd
      when signalled (closeFenceFd fd)
      pure signalled
    (False, Nothing) -> dmabufReady attributes
  if not finished
    then awaitFence w identifier current attributes explicit >> pure False
    else
      if copyOnly w || not working
        then copyDmabuf
        else importAndShow
  where
    -- Memory of a GPU is read slowly by the CPU, as slowly as a few megabytes per
    -- second, which would hold up the whole game. So a window which is slow to copy
    -- is copied less often.
    copyDmabuf = do
      waiting <- takeFromWindow w identifier (\x -> (x {windowCooldown = max 0 (windowCooldown x - 1)}, windowCooldown x))
      if fromMaybe 0 waiting > 0
        then pure False
        else do
          began <- liftIO getMonotonicTimeNSec
          presentShared w identifier shown current (describeDmabuf attributes) (dmabufTryCopyBgra attributes)
          end <- liftIO getMonotonicTimeNSec
          modifyWindow w identifier (\x -> x {windowCooldown = cooldownAfter (fromIntegral (end - began) / 1000000)})
          pure True
    importAndShow = do
      known <- maybe [] windowImports . findWindow identifier . windows <$> readState w
      imported <- case [imported | (buffer, imported, _) <- known, buffer == current] of
        found : _ -> pure (Just found)
        [] -> importBuffer (presenter w) attributes >>= either refused kept
      maybe copyDmabuf showImported imported
    refused reason = do
      say ("[WAYLAND] " ++ reason ++ "; DMA-BUFs are copied through the CPU from now on")
      modifyState w (\s -> s {importWorks = False})
      pure Nothing
    kept fresh = do
      signal <- bufferDestroy current
      listener <- listen signal (\(_ :: Ptr ()) -> forgetImport w identifier current)
      modifyWindow w identifier (\x -> x {windowImports = (current, fresh, listener) : windowImports x})
      pure (Just fresh)
    showImported image = do
      old <- viewOf w identifier
      -- The images in shared memory are not needed any more
      mapM_ (destroyRing (presenter w)) (old >>= viewRing)
      texture <- textureOf old shown
      scale <- scaleOf w identifier
      let size = (dmabufWidth attributes, dmabufHeight attributes)
      units <- unitsOf w identifier size scale
      when (isNothing old) $ say ("[WAYLAND] Window " ++ show identifier ++ ": " ++ show (fst size) ++ "x" ++ show (snd size) ++ " pixels as a DMA-BUF" ++ describeScale scale ++ describeUnits size scale units)
      when (fmap viewShape old /= Just (size, units) || isJust (old >>= viewRing)) $
        showRegion shown size units (imageWidth (importedImage image))
      texture2DRDSetTextureRdRid texture (importedTexture image)
      notePerf w noteImport
      setOpaque w identifier shown (importedOpaque image)
      -- The buffer is what the GPU reads now, and a lock passes to it: the one which the window held
      -- for the commit, or, for a buffer which was waited for (see 'awaitFence'), the one which it was
      -- waited with. Not both: a buffer which was waited for is the newest one when nothing has been
      -- committed since, so it is held for the commit as well, and that lock is let go of with the
      -- next commit, as that of any buffer is. If it passed too, a lock would be left, and the buffer
      -- would never be let go of: the client, which uses its buffers in turn, would wait for it
      -- for good and stop drawing. The one before it may go once the frames which could still read it
      -- are over, unless it is the same.
      previous <- takeFromWindow w identifier $ \x ->
        (x {windowView = Just (View texture size units Nothing), windowReading = Just current, windowBuffer = if not awaited && windowBuffer x == Just current then Nothing else windowBuffer x}, windowReading x)
      forM_ (join previous) $ \before ->
        if before == current
          then bufferUnlock before
          else unlockLater (presenter w) before
      pure True

-- | A buffer which the client has not finished drawing on is not shown, and is not let go of
-- either: its fence is put on the event loop, and once it is signalled the buffer is the one
-- which is shown next. Waiting only for the newest buffer of the client does not work for one
-- which commits a new buffer every frame, as every one of them is still being drawn on when it
-- is looked at, and is let go of when the next comes. Only one fence is waited for at a time, so
-- that the buffers which are locked are few.
awaitFence :: Server -> WindowId -> Ptr Buffer -> Dmabuf -> Maybe Int -> GodotM ()
awaitFence w identifier current attributes explicit = do
  waiting <- maybe False (isJust . windowFence) . findWindow identifier . windows <$> readState w
  if waiting
    then -- One fence at a time: the acquire point is kept for when the wait is over
      forM_ explicit $ \fd -> modifyWindow w identifier (\x -> x {windowAcquire = Just (current, fd)})
    else do
      -- The fence of the client when it uses explicit synchronization, the fences of the buffer if not
      found <- maybe (dmabufFenceFd attributes) (pure . Just) explicit
      forM_ found $ \fd -> do
        bufferLock current
        source <- addReadable (loop w) fd (fenceFinished w identifier current fd)
        case source of
          Just watched -> modifyWindow w identifier (\x -> x {windowFence = Just (Fence current fd watched)})
          Nothing -> bufferUnlock current >> closeFenceFd fd

-- | The acquire point which the buffer came with, if its client uses explicit synchronization. The
-- caller has the descriptor from then on, and closes it.
takeAcquire :: Server -> WindowId -> Ptr Buffer -> GodotM (Maybe Int)
takeAcquire w identifier buffer =
  join
    <$> takeFromWindow
      w
      identifier
      ( \x -> case windowAcquire x of
          Just (acquired, fd) | acquired == buffer -> (x {windowAcquire = Nothing}, Just fd)
          _ -> (x, Nothing)
      )

-- | The fence which was waited for is signalled, so the buffer is the next to show. It is not
-- looked at again after this: once the buffer is imported, the fences which the kernel keeps for it
-- include those of the jobs of the engine which draws with it, which are never all over when it
-- is looked at.
fenceFinished :: Server -> WindowId -> Ptr Buffer -> Int -> GodotM ()
fenceFinished w identifier buffer fd = do
  taken <- takeFromWindow w identifier $ \x -> (x {windowFence = Nothing}, windowFence x)
  forM_ (join taken) $ \(Fence _ _ source) -> removeSource source
  closeFenceFd fd
  -- A window which is gone has no one to show it to
  present <- isJust . findWindow identifier . windows <$> readState w
  if present
    then do
      older <- takeFromWindow w identifier $ \x -> (x {windowReady = Just buffer}, windowReady x)
      forM_ (join older) bufferUnlock
    else bufferUnlock buffer

-- | The buffer has been destroyed, so the image which was made of it is not
-- needed any more.
forgetImport :: Server -> WindowId -> Ptr Buffer -> GodotM ()
forgetImport w identifier buffer = do
  gone <- takeFromWindow w identifier $ \x ->
    let (destroyed, kept) = partition (\(candidate, _, _) -> candidate == buffer) (windowImports x)
     in (x {windowImports = kept}, destroyed)
  mapM_ (forgetImports w) gone

-- | Makes the material ignore the alpha of its texture, or not. A DMA-BUF of a
-- format without alpha has an unused byte where the alpha would be, and nothing
-- says what is in it.
setOpaque :: Server -> WindowId -> Shown -> Bool -> GodotM ()
setOpaque w identifier shown wanted = do
  previous <- takeFromWindow w identifier (\x -> (x {windowOpaque = wanted}, windowOpaque x))
  when (previous == Just (not wanted)) $
    shaderMaterialSetShaderParameter (shownMaterial shown) "opaque" (VariantBool wanted)

-- Input -----------------------------------------------------------------------

-- | Where the ray of the mouse hits the nearest window: the window, the distance
-- along the ray, and the position in the window in pixels.
windowAt :: Server -> (Vector3, Vector3) -> GodotM (Maybe (Window, Float, Double, Double))
windowAt w (origin, direction) = do
  ws <- windows <$> readState w
  -- The icon of a drag is where the pointer is, and is not pointed at
  hits <- forM [x | x <- ws, not (isDragIcon x)] $ \window -> case (windowShown window, windowView window) of
    (Just shown, Just view) -> do
      Transform3D (Basis rowX rowY rowZ) place <- node3DGetGlobalTransform (shownNode shown)
      -- A window which is scaled is as many times larger as the scale says, and the
      -- ray is measured in meters of the room
      let frame = frameOfRows place rowX rowY rowZ
      pure [(window, distance, x, y) | Just (distance, x, y) <- [rayHit (unscaled frame) (viewLogical view) (pixelsPerMeter / scaleOfFrame frame) origin direction]]
    _ -> pure []
  pure (nearest (concat hits))

isDragIcon :: Window -> Bool
isDragIcon window = case windowKind window of
  KindDragIcon -> True
  _ -> False

-- | The ray which the mouse at the position makes, from the camera.
rayOf :: Server -> (Float, Float) -> GodotM (Vector3, Vector3)
rayOf w (x, y) = (,) <$> camera3DProjectRayOrigin (camera w) (Vector2 x y) <*> camera3DProjectRayNormal (camera w) (Vector2 x y)

-- | The size in pixels of the window of the game.
gameSize :: Server -> GodotM (Float, Float)
gameSize w = do
  found <- nodeGetViewport (camera w)
  case found of
    Nothing -> pure (1280, 720)
    Just viewport -> do
      Rect2 _ (Vector2 width height) <- viewportGetVisibleRect viewport
      pure (width, height)

-- | Hands an event of the engine to the compositor. Returns True if it was meant
-- for the compositor, so that nothing else is to use it. Only the keys are: the
-- pointer is the head, and the mouse of the PC is not used.
serverInput :: InputEvent -> Server -> GodotM Bool
serverInput event w = do
  kind <- inputEventKind event
  time <- clock <$> readState w
  consumed <- case kind of
    InputEventKindInputEventKey key -> do
      code <- inputEventKeyGetPhysicalKeycode key
      pressed <- inputEventIsPressed key
      echo <- inputEventIsEcho key
      when (debugKeys w) $ do
        keycode <- inputEventKeyGetKeycode key
        label <- inputEventKeyGetKeyLabel key
        unicode <- inputEventKeyGetUnicode key
        say ("[DEBUG] key physical=" ++ show code ++ " keycode=" ++ show keycode ++ " label=" ++ show label ++ " unicode=" ++ show unicode ++ " pressed=" ++ show pressed ++ " echo=" ++ show echo ++ " evdev=" ++ show (evdevKey code))
      routeKeyPress w time code pressed echo
      pure True
    _ -> pure False
  -- What the clients are to hear of this goes out now, not with the next frame
  displayFlushClients (display w)
  pure consumed

-- | Sends a key where the bindings say: a command of the compositor, or the window with the
-- keyboard focus.
routeKeyPress :: Server -> Word32 -> Key -> Bool -> Bool -> GodotM ()
routeKeyPress w time code pressed echo = do
  current <- readState w
  now <- getLive w
  let (route, keyState') = routeKey (liveBindings now) (captured current) code pressed echo (keyState current)
  modifyState w (\s -> s {keyState = keyState'})
  case route of
    RunCommand command -> runCommand command w
    Released command -> releaseCommand command w
    Swallow -> pure ()
    Ignore -> pure ()
    ToClient -> keyPressed w time code pressed

-- Keys of the devices ---------------------------------------------------------------

-- | Opens the seat for its keyboards, if the game runs on the headless display server, which
-- hears of no key from the engine. Without a seat (a sandbox, or a session which another
-- compositor holds) the game goes on without keys, and the log says why.
openDeviceKeys :: GodotM (Maybe (Ptr Libinput))
openDeviceKeys = do
  server <- displayServerSingleton
  name <- displayServerGetName server
  if name /= "headless"
    then pure Nothing
    else do
      opened <- Libinput.open Nothing
      case opened of
        Left errno -> do
          say ("[WAYLAND] Could not open a seat to read the keyboards, so the game hears of no key: " ++ show (errnoToIOError "seat" errno Nothing Nothing))
          pure Nothing
        Right input -> do
          say "[WAYLAND] The keyboards of the seat are read with libinput"
          pure (Just input)

-- | Hands the keys which the devices gave since the last frame to the compositor. A seat which
-- fails is closed, and the game goes on without keys.
pollDeviceKeys :: Server -> GodotM ()
pollDeviceKeys w = do
  opened <- readIORef (deviceKeys w)
  forM_ opened $ \input -> do
    dispatched <- Libinput.dispatch input
    case dispatched of
      Left errno -> do
        say ("[WAYLAND] Reading the keyboards failed, so the game hears of no key any more: " ++ show (errnoToIOError "libinput" errno Nothing Nothing))
        Libinput.close input
        writeIORef (deviceKeys w) Nothing
      Right () -> drainDeviceKeys w input

drainDeviceKeys :: Server -> Ptr Libinput -> GodotM ()
drainDeviceKeys w input = do
  event <- Libinput.nextKey input
  forM_ event $ \key -> do
    deviceKey w key
    drainDeviceKeys w input

-- | A key of a device. Libinput does not repeat keys, as the clients do it themselves. A key
-- which Godot has no name for goes to the client without the bindings.
deviceKey :: Server -> KeyEvent -> GodotM ()
deviceKey w (KeyEvent code pressed _) = do
  time <- clock <$> readState w
  when (debugKeys w) $
    say ("[DEBUG] device key code=" ++ show code ++ " pressed=" ++ show pressed ++ " key=" ++ show (keyOfEvdev code))
  case keyOfEvdev code of
    Nothing -> keyboardKey (keyboard w) time code pressed
    Just key -> routeKeyPress w time key pressed False

-- | Does what a key of the compositor itself says. No client hears of these keys.
runCommand :: Command -> Server -> GodotM ()
runCommand command w = case command of
  Do TerminateWindow -> closeFocused w
  Do (Shell line) -> runShell w line
  Do (Click button) -> clickButton w button
  Do (Hold button) -> holdButton w button
  Do (Scroll direction) -> scrollPointer w direction
  Do MoveWindow -> moveWindow w
  Do (ScaleWindow scale) -> zoomHovered w (case scale of Larger -> 1; Smaller -> -1)
  Do Quit -> quitGame w
  ToggleCapture -> toggleCapture w

-- | Quits the game, with the exit code 0. The scene is freed as it is when the window of the
-- game is closed, which stops the compositor (see 'stopServer').
quitGame :: Server -> GodotM ()
quitGame w = do
  say "[WAYLAND] Quit is pressed; the game quits"
  tree <- nodeGetTree (parent w)
  forM_ tree $ \found -> sceneTreeQuit found 0

-- | What a key of the compositor does when it is released, after it has run. A key
-- which holds lets go with it, unless one press holds and the next lets go.
releaseCommand :: Command -> Server -> GodotM ()
releaseCommand command w = do
  holdBehavior <- liveHolding <$> getLive w
  case command of
    Do (Hold button) | holdBehavior == WhileHeld -> releaseButton w button
    Do MoveWindow | holdBehavior == WhileHeld -> dropGrab w
    _ -> pure ()

-- | The ray of the pointer: straight ahead from the camera, which takes the point of
-- view of the head.
headRay :: Server -> GodotM (Vector3, Vector3)
headRay w = do
  (width, height) <- gameSize w
  rayOf w (width / 2, height / 2)

-- | Moves the pointer to where the head points now, and the window which is held with
-- it. It is done in every frame, as the head moves without an event of the engine.
updatePointer :: Server -> GodotM ()
updatePointer w = do
  endDrag w
  current <- readState w
  ray <- headRay w
  case grab current of
    Just held -> carryWindow w held ray
    Nothing -> pointerOver w (clock current) ray

-- | When a drag ends the seat leaves the pointer without a window, so the window which it is over
-- is told that the pointer is in it once more, as it is when the pointer enters it.
endDrag :: Server -> GodotM ()
endDrag w = do
  was <- dragging <$> readState w
  when was $ do
    going <- seatDragging (seat w)
    unless going $ do
      modifyState w (\x -> x {dragging = False, hovered = Nothing})
      -- The icon goes with the drag, though its client may keep the surface for a while
      icons <- filter isDragIcon . windows <$> readState w
      forM_ icons (onDestroy w . windowId)
      unless (null icons) $ say "[DRAG] The icon of the drag is gone"

-- | The window which the pointer holds goes where the head points, turned to face the
-- player, at the distance it was held at.
carryWindow :: Server -> Grab -> (Vector3, Vector3) -> GodotM ()
carryWindow w held (origin, direction) = do
  let (position, yaw, pitch) = grabbedPose origin direction (grabDistance held) (grabCenter held)
      (point, _, _) = facingHead origin direction (grabDistance held)
  withWindow w (grabWindow held) $ \window -> forM_ (windowShown window) $ \shown -> do
    node3DSetPosition (shownNode shown) position
    node3DSetRotation (shownNode shown) (Vector3 pitch yaw 0)
  node3DSetVisible (marker w) True
  node3DSetGlobalPosition (marker w) point

-- | The pointer is over what the ray hits: the ball goes there, the client under it is
-- told, and the window which the pointer enters has the keyboard focus. When the pointer
-- leaves every window, the focus stays where it is.
pointerOver :: Server -> Word32 -> (Vector3, Vector3) -> GodotM ()
pointerOver w time ray@(origin, Vector3 dx dy dz) = do
  found <- windowAt w ray
  -- The ball is where the ray ends: at the window, or a little way ahead
  let reach = markerReach (fmap (\(_, distance, _, _) -> distance) found) spawnDistance
      Vector3 ox oy oz = origin
  node3DSetVisible (marker w) True
  node3DSetGlobalPosition (marker w) (Vector3 (ox + dx * reach) (oy + dy * reach) (oz + dz * reach))
  before <- hovered <$> readState w
  let now = fmap (\(window, _, _, _) -> windowId window) found
  modifyState w (\s -> s {hovered = now})
  case (pointerStep before now, found) of
    (Entered, Just (window, _, x, y)) -> do
      focusUnder w window
      pointerNotifyEnter (seat w) (windowSurface window) x y
      pointerNotifyFrame (seat w)
      modifyState w (\s -> s {pointerAt = (x, y)})
    (Moved, Just (_, _, x, y)) -> do
      moved <- (/= (x, y)) . pointerAt <$> readState w
      when moved $ do
        pointerNotifyMotion (seat w) time x y
        pointerNotifyFrame (seat w)
        modifyState w (\s -> s {pointerAt = (x, y)})
    (Left', _) -> pointerClearFocus (seat w)
    _ -> pure ()

-- | Gives the keyboard focus to the window which the surface is on, if that takes it: a
-- popup or a subsurface does not, as the window under it does.
focusUnder :: Server -> Window -> GodotM ()
focusUnder w window = do
  everyone <- windows <$> readState w
  let root = rootOf [(windowId x, windowParent x) | x <- everyone] (windowId window)
  forM_ (findWindow root everyone) $ \rootWindow -> do
    wants <- wantsFocus rootWindow
    when wants $ focusWindow w root

-- Buttons, the wheel, and the windows ----------------------------------------------

-- | Tells the window under the pointer that a button is pressed, or let go of. A press
-- gives the window the focus too, as the pointer may have been put there by a window
-- which does not take it.
sendButton :: Server -> Button -> Bool -> GodotM ()
sendButton w button pressed = do
  current <- readState w
  forM_ (hovered current >>= (`findWindow` windows current)) $ \window -> do
    when pressed $ focusUnder w window
    pointerNotifyButton (seat w) (clock current) (buttonCode button) pressed
    pointerNotifyFrame (seat w)

-- | Presses the button and lets it go.
clickButton :: Server -> Button -> GodotM ()
clickButton w button = sendButton w button True >> sendButton w button False

pressButton :: Server -> Button -> GodotM ()
pressButton w button = do
  modifyState w (\s -> s {heldButtons = Set.insert button (heldButtons s)})
  sendButton w button True

releaseButton :: Server -> Button -> GodotM ()
releaseButton w button = do
  modifyState w (\s -> s {heldButtons = Set.delete button (heldButtons s)})
  sendButton w button False

-- | The key of 'Hold' is pressed: the button goes down, or, if one press holds and the
-- next lets go, it goes up when it is down.
holdButton :: Server -> Button -> GodotM ()
holdButton w button = do
  down <- Set.member button . heldButtons <$> readState w
  behavior <- liveHolding <$> getLive w
  case (behavior, down) of
    (_, False) -> pressButton w button
    (Toggle, True) -> releaseButton w button
    (WhileHeld, True) -> pure ()

-- | Turns the wheel of the pointer by a step.
scrollPointer :: Server -> Direction -> GodotM ()
scrollPointer w direction = do
  current <- readState w
  when (isJust (hovered current)) $ do
    let WheelStep vertical value steps = scrollOf direction
    pointerNotifyAxis (seat w) (clock current) vertical value steps
    pointerNotifyFrame (seat w)

-- | The key of 'MoveWindow' is pressed: the window under the pointer is held, or, if one
-- press holds and the next lets go, the window which is held is let go of.
moveWindow :: Server -> GodotM ()
moveWindow w = do
  holding <- grab <$> readState w
  behavior <- liveHolding <$> getLive w
  case (behavior, holding) of
    (_, Nothing) -> void (startGrab w)
    (Toggle, Just _) -> dropGrab w
    (WhileHeld, Just _) -> pure ()

dropGrab :: Server -> GodotM ()
dropGrab w = modifyState w (\s -> s {grab = Nothing})

-- | Takes hold of the window of a client which is under the pointer. A popup, a layer
-- surface, a subsurface and a window of an X11 client which the window manager leaves alone are not
-- held: they are put by their clients.
startGrab :: Server -> GodotM Bool
startGrab w = do
  ray <- headRay w
  found <- windowAt w ray
  case found of
    Just (window, distance, x, y)
      | Just shown <- windowShown window,
        Just view <- windowView window -> do
          managed <- isManaged window
          if managed
            then do
              Vector3 scale _ _ <- node3DGetScale (shownNode shown)
              modifyState w (\s -> s {grab = Just (Grab (windowId window) distance (grabOffset (viewLogical view) (x, y) scale))})
              focusWindow w (windowId window)
              pure True
            else pure False
    _ -> pure False

-- | Asks the client of the window under the pointer to draw it larger by the steps, or
-- smaller for a negative number: a tenth for each, from the size it had at the start.
-- How the window is shown follows from what the client does (see 'settleZoom').
zoomHovered :: Server -> Int -> GodotM ()
zoomHovered w steps = do
  current <- readState w
  forM_ (hovered current >>= (`findWindow` windows current)) $ \window -> do
    managed <- isManaged window
    case windowBase window of
      Just base | managed -> do
        let zoom = scaledBy steps (windowZoom window)
            (width, height) = requestedSize base zoom
        modifyWindow w (windowId window) (\x -> x {windowZoom = zoom})
        askForSize window width height
      _ -> pure ()

-- | Keeps what a window is shown at in step with what its client does. The size of its
-- window at the start is noted when it is first known. After that the window is shown as
-- much larger as the client was asked to make it, with the pixels it has (see
-- 'displayScale'), so that a client which does not do as it is asked is larger all the same.
settleZoom :: Server -> GodotM ()
settleZoom w = do
  everyone <- windows <$> readState w
  forM_ everyone $ \window -> do
    size <- managedSize window
    forM_ size $ \(width, height) ->
      case windowBase window of
        Nothing -> when (width > 0 && height > 0) $ modifyWindow w (windowId window) (\x -> x {windowBase = Just (width, height)})
        Just base -> forM_ (windowShown window) $ \shown -> do
          let scale = windowStartScale window * displayScale (windowZoom window) (requestedSize base (windowZoom window)) (width, height)
          Vector3 now _ _ <- node3DGetScale (shownNode shown)
          when (abs (now - scale) > 1.0e-4) $ node3DSetScale (shownNode shown) (Vector3 scale scale scale)

-- | Whether the window is one of a client which the player moves and scales: a window of the
-- xdg shell, or a window of an X11 client which the window manager manages, not one which it
-- leaves alone (a menu), which its client puts.
isManaged :: Window -> GodotM Bool
isManaged window = case windowKind window of
  KindToplevel _ -> pure True
  KindXwayland xsurface -> not <$> xwaylandSurfaceIsPopup xsurface
  _ -> pure False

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
  _ -> pure Nothing

-- | Asks the client of the window to draw it at the size.
askForSize :: Window -> Int -> Int -> GodotM ()
askForSize window width height = case windowKind window of
  KindToplevel toplevel -> toplevelSetSize toplevel width height
  KindXwayland xsurface -> do
    (x, y, _, _) <- xwaylandSurfaceGeometry xsurface
    xwaylandSurfaceConfigure xsurface (x, y) (width, height)
  _ -> pure ()

-- | Gives a key to the keyboard of the seat, which hands it to the window with the focus, if
-- there is one. The keyboard hears of every key all the same: it keeps what is held, and
-- the next window to get the focus is told of that. A release which was kept from it, as the
-- window went while the key was down, would leave the key held for good, and the next window
-- would see Control held, for one.
keyPressed :: Server -> Word32 -> Key -> Bool -> GodotM ()
keyPressed w time code pressed =
  forM_ (evdevKey code) $
    \linuxCode -> keyboardKey (keyboard w) time linuxCode pressed

-- Commands --------------------------------------------------------------------

-- | Runs a command of the shell (@sh -c@), on the display of the compositor and in
-- the working directory of the configuration, as a client is started.
runShell :: Server -> String -> GodotM ()
runShell w command = startOnDisplay w command "sh" ["-c", command]

-- | Starts a program, which is told of the display of the compositor, in the working
-- directory of the configuration, and is not waited for. The name is what the log
-- calls it. A program which cannot be started is told of, and does not stop the game.
startOnDisplay :: Server -> String -> FilePath -> [String] -> GodotM ()
startOnDisplay w name program arguments = case socketName w of
  Nothing -> say "[WAYLAND] There is no socket to start a client on"
  Just socket -> do
    environment <- liftIO getEnvironment
    directory <- liveDirectory <$> getLive w
    liftIO $ do
      started <- try (createProcess (proc program arguments) {env = Just (clientEnvironment socket (xwaylandDisplay w) environment), cwd = Just directory})
      case started of
        Left failure -> hPutStrLn stderr ("[WAYLAND] Could not start " ++ name ++ ": " ++ show (failure :: IOException))
        -- Reaps the child when it ends
        Right (_, _, _, handle) -> void (forkIO (void (waitForProcess handle)))

-- | Asks the client of the window with the keyboard focus to close it.
closeFocused :: Server -> GodotM ()
closeFocused w = do
  s <- readState w
  forM_ (focused s >>= (`findWindow` windows s)) $ \window -> case windowKind window of
    KindToplevel toplevel -> toplevelSendClose toplevel
    KindLayer layer -> layerSurfaceClose layer
    KindXwayland xsurface -> xwaylandSurfaceClose xsurface
    _ -> pure ()

-- | Captures the mouse, or gives it back. A captured mouse moves the ball in the
-- room and can be used with the window of the game out of sight; the real mouse
-- of the PC cannot leave the window then.
toggleCapture :: Server -> GodotM ()
toggleCapture w = do
  now <- not . captured <$> readState w
  modifyState w (\s -> s {captured = now})
  setMouseMode now
  holdShortcuts w now
  say ("[WAYLAND] The mouse is " ++ (if now then "captured" else "released"))
