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
import Control.Monad
  ( filterM,
    forM,
    forM_,
    unless,
    void,
    when,
  )
import Data.Bits (complement, shiftR, (.&.), (.|.))
import Data.Either (isRight)
import Data.List (partition)
import Data.Maybe
  ( isJust,
    isNothing,
  )
import Data.Set qualified as Set
import Data.Word
  ( Word32,
    Word64,
  )
import Foreign.C.Error (errnoToIOError)
import Foreign.Ptr
  ( Ptr,
    intPtrToPtr,
    nullPtr,
  )
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (RTSStats (..), getRTSStats, getRTSStatsEnabled)
import Godot.ClassTypes
  ( Camera3D,
    InputEvent,
    MeshInstance3D,
    Node3DTag,
    NodeTag,
    Shader,
    asMesh,
  )
import Godot.Classes.C (camera3DProjectRayNormal, camera3DProjectRayOrigin)
import Godot.Classes.D
  ( displayServerGetName,
    displayServerSingleton,
    displayServerWindowGetNativeHandle,
  )
import Godot.Classes.I (imageSavePng, inputEventIsEcho, inputEventIsPressed, inputEventKeyGetKeyLabel, inputEventKeyGetKeycode, inputEventKeyGetPhysicalKeycode, inputEventKeyGetUnicode, inputSetMouseMode, inputSingleton)
import Godot.Classes.M
  ( meshInstance3DSetMesh,
    newMeshInstance3D,
  )
import Godot.Classes.N
  ( node3DGetGlobalTransform,
    node3DGetScale,
    node3DSetGlobalPosition,
    node3DSetPosition,
    node3DSetRotation,
    node3DSetScale,
    node3DSetVisible,
    nodeAddChild,
    nodeGetTree,
    nodeGetViewport,
    nodeSetName,
  )
import Godot.Classes.R (renderingDeviceGetDriverResource, renderingServerGetRenderingDevice, renderingServerGetRenderingInfo, renderingServerSingleton, renderingServerViewportGetMeasuredRenderTimeCpu, renderingServerViewportGetMeasuredRenderTimeGpu, renderingServerViewportSetMeasureRenderTime)
import Godot.Classes.S
  ( newShader,
    newSphereMesh,
    sceneTreeQuit,
    shaderSetCode,
    sphereMeshSetHeight,
    sphereMeshSetRadius,
  )
import Godot.Classes.T (texture2DGetImage)
import Godot.Classes.V (viewportGetTexture, viewportGetViewportRid, viewportGetVisibleRect)
import Godot.Core (Basis (..), GodotM, MonadIO (..), Obj, ObjectTag, RID (..), Rect2 (..), Transform3D (..), Vector2 (..), Vector3 (..))
import Godot.Enums.D (DisplayServerHandleType (..))
import Godot.Enums.I (InputMouseMode (..))
import Godot.Enums.K (Key (..))
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Enums.R (RenderingDeviceDriverResource (..), RenderingServerRenderingInfo (..))
import Godot.Kinds.I (InputEventKind (..), inputEventKind)
import Libinput (KeyEvent (KeyEvent), Libinput)
import Libinput qualified
import Simula.Bench
  ( Event (..),
    Phase (..),
    advance,
    begin,
    clientCommand,
    currentPhase,
    describePhase,
    describeSample,
    describeTotals,
    doneLine,
    gridOffsets,
    scenario,
  )
import Simula.Debug qualified as D
import Simula.Keybinding
  ( Action (..),
    Binding,
    Button (..),
    Command (..),
    Direction,
    Hold (..),
    HoldBehavior (..),
    KeyRoute (..),
    Scale (..),
    holdStep,
    initialKeyState,
    letsGoWithKey,
    routeKey,
  )
import Simula.Launch (clientEnvironment)
import Simula.Wayland.Clipboard (emptyClipboard)
import Simula.Wayland.Drag (dragEnded)
import Simula.Wayland.Focus (focusWindow)
import Simula.Wayland.Inject qualified as Inject
import Simula.Wayland.InputMethod qualified as IME
import Simula.Wayland.Keymap (evdevKey, keyOfEvdev)
import Simula.Wayland.Kinds
  ( askForSize,
    closeWindow,
    isManaged,
    managedSize,
    wantsFocus,
  )
import Simula.Wayland.Perf
  ( Rts (Rts),
    describePerf,
    emptyPerf,
    noteFrame,
    noteMemory,
    noteRendered,
    noteRts,
    noteWindows,
    noteWork,
    perfNumbers,
    reportDue,
    restart,
  )
import Simula.Wayland.Placement
  ( followHeads,
    headTargetAt,
    placeDragIcons,
    placeOnParent,
  )
import Simula.Wayland.Present
  ( Presenter,
    advanceFrame,
    drainGraveyard,
    newPresenter,
  )
import Simula.Wayland.Presenting
  ( dropView,
    upload,
  )
import Simula.Wayland.Script qualified as Script
import Simula.Wayland.Selection (carryClipboard, copied)
import Simula.Wayland.Stack
  ( PointerStep (Entered, Left', Moved),
    WheelStep (WheelStep),
    buttonCode,
    markerReach,
    nearest,
    pointerStep,
    rootOf,
    scrollOf,
  )
import Simula.Wayland.Types
  ( Grab (..),
    Kind (..),
    Live (..),
    Server (..),
    Shown (..),
    State (..),
    Window (..),
    findWindow,
    getLive,
    isDragIcon,
    measure,
    modifyState,
    modifyWindow,
    notePerf,
    on,
    outputHeight,
    outputWidth,
    readState,
    reconfigure,
    say,
    viewLogical,
    windowCount,
    withWindow,
  )
import Simula.Wayland.Vulkan
  ( initVulkan,
    probeDmabuf,
    renderNode,
  )
import Simula.Wayland.Windows (newDragIcon, newInputPopup, newLayerSurface, newToplevel, newXwaylandSurface, onDestroy)
import Simula.Window
  ( displayScale,
    facingHead,
    frameOfRows,
    grabOffset,
    grabbedPose,
    headAxes,
    outputPixels,
    pixelsPerMeter,
    rayHit,
    requestedSize,
    scaleOfFrame,
    scaledBy,
    spawnDistance,
    unscaled,
  )
import System.Directory (doesFileExist)
import System.Environment (getEnvironment)
import System.IO (hPutStrLn, stderr)
import System.Posix.IO (OpenFileFlags (..), OpenMode (ReadWrite), defaultFileFlags, openFd)
import System.Posix.Types (Fd)
import System.Process (CreateProcess (..), createProcess, proc, waitForProcess)
import UnliftIO.IORef
  ( modifyIORef',
    newIORef,
    readIORef,
    writeIORef,
  )
import Wlroots.Buffer
  ( linuxDmabufCreate,
    shmCreate,
  )
import Wlroots.Compositor
  ( compositorCreate,
    compositorKeepBuffers,
    dataDeviceManagerCreate,
    subcompositorCreate,
    surfaceMapped,
    surfacePointAcceptsInput,
    surfaceSendFrameDone,
    viewporterCreate,
  )
import Wlroots.LayerShell
  ( Layer,
    layerShellCreate,
    layerShellNewSurface,
  )
import Wlroots.Output
  ( backendDestroy,
    backendStart,
    headlessBackendCreate,
    outputCreate,
    outputSetScale,
  )
import Wlroots.Seat
  ( Capability (HasKeyboard, HasPointer),
    DragRequest,
    dragObey,
    dragRequestIcon,
    keyboardCreate,
    keyboardDestroy,
    keyboardKey,
    pointerClearFocus,
    pointerNotifyAxis,
    pointerNotifyButton,
    pointerNotifyEnter,
    pointerNotifyFrame,
    pointerNotifyMotion,
    seatCreate,
    seatDragging,
    seatHideModifiers,
    seatRequestSetSelection,
    seatRequestStartDrag,
    seatSetCapabilities,
    seatShowModifiers,
  )
import Wlroots.ShortcutsInhibit
  ( Shortcuts,
    shortcutsInhibit,
    shortcutsNew,
    shortcutsRelease,
  )
import Wlroots.SyncObj
  ( syncobjManagerCreate,
  )
import Wlroots.Wayland
  ( Display,
    displayAddSocketAuto,
    displayCreate,
    displayDestroy,
    displayDestroyClients,
    displayFlushClients,
    displayGetEventLoop,
    eventLoopDispatch,
    listen,
    unlisten,
  )
import Wlroots.XdgShell
  ( toplevelSendClose,
    xdgShellCreate,
    xdgShellNewToplevel,
  )
import Wlroots.Xwayland
  ( xwaylandCreate,
    xwaylandDestroy,
    xwaylandDisplayName,
    xwaylandNewSurface,
    xwaylandReady,
    xwaylandSetSeat,
  )

-- Life cycle ------------------------------------------------------------------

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
startServer :: Obj (ObjectTag (NodeTag (Node3DTag ()))) -> Camera3D -> Bool -> FilePath -> [String] -> [Binding] -> (Layer -> Bool) -> Float -> Float -> HoldBehavior -> Int -> Maybe (Int, Int) -> Float -> Bool -> D.Debug -> GodotM (Maybe Server)
startServer object cameraNode capture directory hidden keyBindings followed angle widthAngle holding scale windowSize windowScale withXwayland options = do
  made <- presenterOf options
  case made of
    Nothing -> do
      say "[WAYLAND] The compositor needs a Vulkan renderer (Forward+ or Mobile); it is not started"
      pure Nothing
    Just presenterValue -> Just <$> start object cameraNode capture directory hidden keyBindings followed angle widthAngle holding scale windowSize windowScale withXwayland options presenterValue

start :: Obj (ObjectTag (NodeTag (Node3DTag ()))) -> Camera3D -> Bool -> FilePath -> [String] -> [Binding] -> (Layer -> Bool) -> Float -> Float -> HoldBehavior -> Int -> Maybe (Int, Int) -> Float -> Bool -> D.Debug -> Presenter -> GodotM Server
start object cameraNode capture directory hidden keyBindings followed angle widthAngle holding scale windowSize windowScale withXwayland options presenterValue = do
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
  injectedRef <- forM (D.debugInjectKeys options) $ \path -> do
    say ("[DEBUG] inject-keys in SIMULA_DEBUG: the keys of " ++ path ++ " are handed over as a keyboard would")
    (,) path <$> newIORef 0
  screenshotRef <- forM (D.debugScreenshot options) $ \path -> do
    say ("[DEBUG] screenshot in SIMULA_DEBUG: a picture of the game is saved every two seconds by " ++ path)
    (,) path <$> newIORef (-100000)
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
  stateRef <- newIORef (State [] 1 Nothing [] Nothing 0)
  relayRef <- newIORef Nothing
  clipboardRef <- newIORef emptyClipboard
  scriptRef <- newIORef (Script.fromButton (D.debugButton options))
  listenersRef <- newIORef []
  keysRef <- newIORef initialKeyState
  buttonsRef <- newIORef Set.empty
  clicksRef <- newIORef []
  hiddenRef <- newIORef Nothing
  draggingRef <- newIORef False
  importRef <- newIORef takesDmabuf
  capturedRef <- newIORef capture
  grabRef <- newIORef Nothing
  pointerRef <- newIORef (0, 0)
  hooksRef <- newIORef []
  liveRef <- newIORef (Live directory hidden keyBindings followed angle widthAngle holding windowSize windowScale)
  let created = Server object cameraNode ball code presenterValue displayPtr loopPtr seatPtr keyboardPtr (D.debugCopyDmabuf options) backendPtr socket liveRef held debugging perfRef benchRef scale deviceKeysRef injectedRef screenshotRef madeXwayland xDisplay relayRef clipboardRef scriptRef listenersRef keysRef buttonsRef clicksRef hiddenRef draggingRef importRef capturedRef grabRef pointerRef hooksRef stateRef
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
  writeIORef listenersRef ([listener, layerListener, selectionHeard, dragHeard] ++ xwaylandHeard)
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
  readIORef (listeners w) >>= mapM_ unlisten
  readIORef (inputMethod w) >>= mapM_ IME.stopRelay
  readIORef (xwaylandHooks w) >>= mapM_ (mapM_ unlisten . snd)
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
  letGoOfClicks w
  saveScreenshot w
  -- Frees what is due first, so that the clients hear of the buffers which are
  -- released now in the same flush
  advanceFrame (presenter w)
  displayFlushClients (display w)
  -- After the flush, which is what tells a client to write the text of its copy
  carryClipboard w

-- | Presses and lets go of the left button as the entry @button@ of @SIMULA_DEBUG@ says (see
-- "Simula.Wayland.Script").
runScriptedButton :: Server -> GodotM ()
runScriptedButton w = do
  s <- readState w
  begun <- Script.begin (clock s) (isJust (hovered s)) <$> readIORef (script w)
  writeIORef (script w) begun
  case Script.due (clock s) begun of
    Just (pressed, rest) -> do
      writeIORef (script w) rest
      say ("[DEBUG] The left button is " ++ (if pressed then "pressed" else "let go of"))
      sendButton w ButtonLeft pressed
      runScriptedButton w
    Nothing -> pure ()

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
    writeIORef (dragging w) True
    dragRequestIcon request >>= mapM_ (newDragIcon w)
    forM_ (hovered current >>= (`findWindow` windows current)) $ \window -> do
      (x, y) <- readIORef (pointerAt w)
      pointerNotifyEnter (seat w) (windowSurface window) x y
      pointerNotifyFrame (seat w)

-- What it costs ---------------------------------------------------------------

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
  -- A surface which takes no input where the ray hits it (Firefox leaves the subsurface which it
  -- draws on with none) lets the window below it have the pointer
  taking <- filterM (\(window, _, x, y) -> surfacePointAcceptsInput (windowSurface window) x y) (concat hits)
  pure (nearest taking)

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
  now <- getLive w
  before <- readIORef (keys w)
  isCaptured <- readIORef (captured w)
  let (route, after) = routeKey (liveBindings now) isCaptured code pressed echo before
  writeIORef (keys w) after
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
  injectKeys w
  opened <- readIORef (deviceKeys w)
  forM_ opened $ \input -> do
    dispatched <- Libinput.dispatch input
    case dispatched of
      Left errno -> do
        say ("[WAYLAND] Reading the keyboards failed, so the game hears of no key any more: " ++ show (errnoToIOError "libinput" errno Nothing Nothing))
        Libinput.close input
        writeIORef (deviceKeys w) Nothing
      Right () -> drainDeviceKeys w input

-- | Hands over the keys which the file of @inject-keys@ has gained since the last frame.
-- | Saves what the camera of the game draws, every two seconds, if the entry screenshot of SIMULA_DEBUG
-- asks for it: to the path, with the second of the clock and .png after it.
saveScreenshot :: Server -> GodotM ()
saveScreenshot w = forM_ (screenshots w) $ \(path, lastRef) -> do
  now <- clock <$> readState w
  before <- liftIO (readIORef lastRef)
  when (fromIntegral now - before >= 2000) $ do
    liftIO (writeIORef lastRef (fromIntegral now))
    found <- nodeGetViewport (camera w)
    forM_ found $ \viewport -> do
      texture <- viewportGetTexture viewport
      forM_ texture $ \shown -> do
        image <- texture2DGetImage shown
        forM_ image $ \picture -> imageSavePng picture (path ++ "-" ++ show (now `div` 1000) ++ ".png")

injectKeys :: Server -> GodotM ()
injectKeys w = forM_ (injectedKeys w) $ \(path, handedRef) -> do
  there <- liftIO (doesFileExist path)
  when there $ do
    contents <- liftIO (readFile path >>= \text -> length text `seq` pure text)
    handed <- readIORef handedRef
    let (keys, total) = Inject.fresh handed contents
    writeIORef handedRef total
    forM_ keys $ \(code, pressed) -> deviceKey w (KeyEvent code pressed 0)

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
  when (letsGoWithKey holdBehavior) $ case command of
    Do (Hold button) -> releaseButton w button
    Do MoveWindow -> dropGrab w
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
  holding <- readIORef (grab w)
  case holding of
    Just held -> carryWindow w held ray
    Nothing -> pointerOver w (clock current) ray

-- | When a drag ends the seat leaves the pointer without a window, so the window which it is over
-- is told that the pointer is in it once more, as it is when the pointer enters it.
endDrag :: Server -> GodotM ()
endDrag w = do
  was <- readIORef (dragging w)
  when was $ do
    going <- seatDragging (seat w)
    when (dragEnded was going) $ do
      writeIORef (dragging w) False
      modifyState w (\x -> x {hovered = Nothing})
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
      writeIORef (pointerAt w) (x, y)
    (Moved, Just (_, _, x, y)) -> do
      moved <- (/= (x, y)) <$> readIORef (pointerAt w)
      when moved $ do
        pointerNotifyMotion (seat w) time x y
        pointerNotifyFrame (seat w)
        writeIORef (pointerAt w) (x, y)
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
-- which does not take it. A press goes nowhere without a window under the pointer; a
-- release always goes to the seat, which keeps what is held: a drag ends with it, and
-- takes every key and button of the clients while it goes on.
sendButton :: Server -> Button -> Bool -> GodotM ()
sendButton w button pressed = do
  current <- readState w
  let under = hovered current >>= (`findWindow` windows current)
      notify = do
        pointerNotifyButton (seat w) (clock current) (buttonCode button) pressed
        pointerNotifyFrame (seat w)
  if pressed
    then forM_ under $ \window -> focusUnder w window >> notify
    else notify

-- | Presses the button, and lets it go a little later ('letGoOfClicks'). A button which goes
-- down and up in the same instant is not a click to every page: the buttons of YouTube and of
-- Niconico did nothing for it, and did for a button which was held for two frames.
clickButton :: Server -> Button -> GodotM ()
clickButton w button = do
  current <- readState w
  now <- liftIO getMonotonicTimeNSec
  -- The modifiers of the binding (Meta) are held while the click is made, and a page does
  -- other things for a click with a modifier; 'letGoOfClicks' tells the client of them again
  seatHideModifiers (seat w)
  liftIO (writeIORef (hiddenModifiers w) (Just now))
  sendButton w button True
  liftIO (modifyIORef' (pendingClicks w) (++ [(button, clock current, now)]))

-- | How long a click holds its button, in nanoseconds.
clickDuration :: Word64
clickDuration = 30 * 1000 * 1000

-- | Lets go of the buttons of the clicks which have been held long enough, with the time of the
-- clock which has passed since they went down, which is not what the clock says when the
-- frames are shorter than a millisecond.
letGoOfClicks :: Server -> GodotM ()
letGoOfClicks w = do
  pending <- liftIO (readIORef (pendingClicks w))
  now <- liftIO getMonotonicTimeNSec
  unless (null pending) $ do
    let (due, waiting) = partition (\(_, _, pressed) -> now - pressed >= clickDuration) pending
    liftIO (writeIORef (pendingClicks w) waiting)
    forM_ due $ \(button, began, pressed) -> do
      -- A key of the person may have changed the modifiers since the press, which the client heard of
      seatHideModifiers (seat w)
      pointerNotifyButton (seat w) (began + fromIntegral ((now - pressed) `div` 1000000)) (buttonCode button) False
      pointerNotifyFrame (seat w)
      liftIO (writeIORef (hiddenModifiers w) (Just now))
  -- The modifiers come back a while after the last button has gone up: a client reads the state of
  -- the modifiers when it handles the click, which is not when it hears of it
  hidden <- liftIO (readIORef (hiddenModifiers w))
  stillWaiting <- liftIO (not . null <$> readIORef (pendingClicks w))
  forM_ hidden $ \since -> when (not stillWaiting && now - since >= clickDuration) $ do
    seatShowModifiers (seat w) (keyboard w)
    liftIO (writeIORef (hiddenModifiers w) Nothing)

pressButton :: Server -> Button -> GodotM ()
pressButton w button = do
  modifyIORef' (heldButtons w) (Set.insert button)
  sendButton w button True

releaseButton :: Server -> Button -> GodotM ()
releaseButton w button = do
  modifyIORef' (heldButtons w) (Set.delete button)
  sendButton w button False

-- | The key of 'Hold' is pressed: the button goes down, or, if one press holds and the
-- next lets go, it goes up when it is down.
holdButton :: Server -> Button -> GodotM ()
holdButton w button = do
  down <- Set.member button <$> readIORef (heldButtons w)
  behavior <- liveHolding <$> getLive w
  case holdStep behavior down of
    Take -> pressButton w button
    Let -> releaseButton w button
    Keep -> pure ()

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
  holding <- readIORef (grab w)
  behavior <- liveHolding <$> getLive w
  case holdStep behavior (isJust holding) of
    Take -> void (startGrab w)
    Let -> dropGrab w
    Keep -> pure ()

dropGrab :: Server -> GodotM ()
dropGrab w = writeIORef (grab w) Nothing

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
              writeIORef (grab w) (Just (Grab (windowId window) distance (grabOffset (viewLogical view) (x, y) scale)))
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
    live <- getLive w
    liftIO $ do
      started <- try (createProcess (proc program arguments) {env = Just (clientEnvironment (liveHidden live) socket (xwaylandDisplay w) environment), cwd = Just (liveDirectory live)})
      case started of
        Left failure -> hPutStrLn stderr ("[WAYLAND] Could not start " ++ name ++ ": " ++ show (failure :: IOException))
        -- Reaps the child when it ends
        Right (_, _, _, handle) -> void (forkIO (void (waitForProcess handle)))

-- | Asks the client of the window with the keyboard focus to close it.
closeFocused :: Server -> GodotM ()
closeFocused w = do
  s <- readState w
  forM_ (focused s >>= (`findWindow` windows s)) closeWindow

-- | Captures the mouse, or gives it back. A captured mouse moves the ball in the
-- room and can be used with the window of the game out of sight; the real mouse
-- of the PC cannot leave the window then.
toggleCapture :: Server -> GodotM ()
toggleCapture w = do
  now <- not <$> readIORef (captured w)
  writeIORef (captured w) now
  setMouseMode now
  holdShortcuts w now
  say ("[WAYLAND] The mouse is " ++ (if now then "captured" else "released"))
