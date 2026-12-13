-- | The @Simula@ node: the root of the game.
--
-- Like the original, it starts OpenXR, builds the headset rig inside a viewport
-- of its own, and adds a desktop camera which takes the point of view of the
-- headset, so that the window of the desktop shows what the player sees. It also
-- runs the Wayland compositor which shows the windows of clients in the room (see
-- "Simula.Wayland").
module Simula
  ( simula,
  )
where

import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (isJust)
import Godot.Class (ClassSpec (..), Lifecycle (AtReady), Ref, extensionClass, getState, putState, virtual)
import Godot.ClassTags (node3DClass)
import Godot.ClassTypes (Camera3D, InputEvent, Node3DTag, NodeTag, XRCamera3D, asNode3D)
import Godot.Classes.C (camera3DMakeCurrent, newCamera3D)
import Godot.Classes.D (displayServerGetName, displayServerSingleton, displayServerWindowSetTitle, displayServerWindowSetVsyncMode)
import Godot.Classes.E (engineSetMaxFps, engineSingleton)
import Godot.Classes.N
  ( node3DGetGlobalTransform,
    node3DSetGlobalTransform,
    node3DSetPosition,
    node3DSetRotation,
    nodeAddChild,
    nodeGetTree,
    nodeGetViewport,
    nodeHasNode,
    nodeSetName,
  )
import Godot.Classes.S (newSubViewport, sceneTreeQuit, subViewportSetSize, subViewportSetUpdateMode)
import Godot.Classes.V (viewportSetTransparentBackground, viewportSetUseXr)
import Godot.Classes.X
  ( newXRCamera3D,
    newXROrigin3D,
    xrInterfaceGetEnvironmentBlendMode,
    xrInterfaceInitialize,
    xrInterfaceSetEnvironmentBlendMode,
    xrServerFindInterface,
    xrServerSingleton,
  )
import Godot.Core (GodotM, Obj, ObjectTag, Vector2i (..), Vector3 (..))
import Godot.Enums.D (DisplayServerVSyncMode (..))
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Enums.S (SubViewportUpdateMode (..))
import Godot.Enums.X (XRInterfaceEnvironmentBlendMode (..))
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantString))
import Godot.Virtuals.N (nodeVirtualExitTree, nodeVirtualInput, nodeVirtualProcess)
import Simula.Config (Configuration (..), FollowView (..), KeyboardShortcut (..), Settings (..), followsLayer, loadSettings)
import Simula.Debug (Debug (..), parseDebug)
import Simula.DebugHead (Motion, poseAt)
import Simula.Keybinding (bindingsFrom)
import Simula.Launch (Launch (..), capturesMouse, decide, startsCompositor)
import Simula.Wayland (Server, processServer, serverInput, startServer, stopServer)
import System.Environment (lookupEnv)

-- | What @_ready@ builds, and what changes while the game runs.
data Rig = Rig
  { -- | The camera of the desktop window
    pancake :: Camera3D,
    -- | The camera which the headset moves; absent without VR
    headset :: Maybe XRCamera3D,
    -- | The Wayland compositor, until the node leaves the tree. Absent when there is
    -- no Vulkan renderer to show the windows with, as in a run without a window.
    compositor :: Maybe Server,
    -- | How the camera of the desktop moves by itself, for debugging; only without
    -- a headset
    debugMotion :: Maybe Motion,
    -- | Seconds since the node was ready
    elapsed :: Double
  }

type Self = Obj (ObjectTag (NodeTag (Node3DTag ())))

-- | The class registered as @Simula@, derived from @Node3D@.
simula :: ClassSpec Rig
simula =
  ClassSpec
    { thisClass = extensionClass "Simula" node3DClass asNode3D,
      lifecycle = AtReady ready,
      virtuals =
        [ virtual nodeVirtualProcess process,
          virtual nodeVirtualInput onInput,
          virtual nodeVirtualExitTree leave
        ],
      methods = [],
      signals = []
    }

ready :: Self -> GodotM Rig
ready root = do
  (debug, debugNotes) <- liftIO (parseDebug <$> lookupEnv "SIMULA_DEBUG")
  launch <-
    liftIO $
      decide (debugSmoke debug) <$> lookupEnv "RUNNING_UNDER_RR" <*> lookupEnv "DEBUG"
  displayServer <- displayServerSingleton
  displayServerWindowSetTitle displayServer "Simula" 0

  rig <- case launch of
    WithVR -> do
      started <- initVR
      if started
        then do
          say "[VR] Initialized VR interface."
          Just <$> buildHeadset root
        else do
          say "[VR] Failed to initialize VR interface."
          pure Nothing
    DesktopOnly -> do
      say "[VR] Not launching VR."
      pure Nothing
    Smoke -> Just <$> buildHeadset root

  -- The desktop camera takes the point of view of the headset, if there is one
  camera <- newCamera3D
  nodeSetName camera "PancakeCamera"
  addChild root camera
  camera3DMakeCurrent camera
  mapM_ (say . ("[DEBUG] " ++)) debugNotes
  -- The player wears the headset, and cannot see the mouse: capture it
  server <-
    if startsCompositor launch
      then do
        (settings, notes) <- liftIO loadSettings
        mapM_ (say . ("[CONFIG] " ++)) notes
        displayName <- displayServerSingleton >>= displayServerGetName
        let headless = displayName == "headless"
        when headless $ say "[WAYLAND] The game runs on headless, where no desktop is under it: the mouse is captured from the start, and the key bindings work"
        when (_passthrough (settingsConfiguration settings)) $ case rig of
          Just eyes | launch == WithVR -> enablePassthrough eyes
          _ -> say "[PASSTHROUGH] _passthrough is on, but no headset runs; it has no effect"
        let shortcuts = [(_keyModifiers k, _key k, _keyAction k) | k <- _keyBindings (settingsConfiguration settings)]
            (keyBindings, keyNotes) = bindingsFrom shortcuts
        mapM_ (say . ("[CONFIG] " ++)) keyNotes
        let view = _followView (settingsConfiguration settings)
        startServer root camera (capturesMouse launch (isJust rig) headless) (settingsWorkingDirectory settings) keyBindings (followsLayer (_followLayers (settingsConfiguration settings))) (realToFrac (_height view)) (realToFrac (_width view)) (_holdBehavior (settingsConfiguration settings)) (settingsOutputScale settings) (settingsDefaultWindowSize settings) (settingsDefaultWindowScale settings) (_xwayland (settingsConfiguration settings)) debug
      else pure Nothing
  motion <- case debugHead debug of
    Nothing -> pure Nothing
    Just found
      | isJust rig -> say "[DEBUG] head-* in SIMULA_DEBUG is ignored while a headset runs" >> pure Nothing
      | otherwise -> say ("[DEBUG] The head moves by itself: " ++ show found) >> pure (Just found)
  let built = Rig camera rig server motion 0
  case launch of
    Smoke -> smoke built root
    _ -> pure built

process :: Ref Rig -> Double -> GodotM ()
process ref delta = do
  rig <- getState ref
  -- Take the point of view of the headset, if it exists.
  forM_ (headset rig) $ \eyes -> do
    transform <- node3DGetGlobalTransform eyes
    node3DSetGlobalTransform (pancake rig) transform
  -- A head which moves by itself, to watch what follows it without a headset
  forM_ (debugMotion rig) $ \motion -> do
    let seconds = elapsed rig + delta
        (Vector3 x y z, yaw, pitch) = poseAt motion seconds
    node3DSetPosition (pancake rig) (Vector3 x y z)
    node3DSetRotation (pancake rig) (Vector3 pitch yaw 0)
    putState ref rig {elapsed = seconds}
  forM_ (compositor rig) (processServer delta)

-- | Hands the mouse and the keyboard to the compositor.
onInput :: Ref Rig -> InputEvent -> GodotM ()
onInput ref event = do
  rig <- getState ref
  forM_ (compositor rig) (serverInput event)

-- | Stops the compositor before the scene is freed, so that nothing calls back
-- into it.
leave :: Ref Rig -> GodotM ()
leave ref = do
  rig <- getState ref
  forM_ (compositor rig) stopServer
  putState ref rig {compositor = Nothing}

-- | Finds the OpenXR interface and initializes it.
--
-- Vsync must be off, and the frame rate unlimited: the runtime paces the frames,
-- and any other limit makes them jitter.
initVR :: GodotM Bool
initVR = do
  server <- xrServerSingleton
  found <- xrServerFindInterface server "OpenXR"
  case found of
    Nothing -> pure False
    Just interface -> do
      ok <- xrInterfaceInitialize interface
      if ok
        then do
          displayServer <- displayServerSingleton
          displayServerWindowSetVsyncMode displayServer DisplayServerVSyncModeDisabled 0
          engine <- engineSingleton
          engineSetMaxFps engine 0
          pure True
        else pure False

-- | Shows the room through the cameras of the headset, behind what is drawn, if the OpenXR
-- runtime takes the alpha blend mode: the background of the viewport of the headset is
-- see-through, so that the runtime blends it with the room. The log says how it went.
enablePassthrough :: XRCamera3D -> GodotM ()
enablePassthrough eyes = do
  server <- xrServerSingleton
  found <- xrServerFindInterface server "OpenXR"
  case found of
    Nothing -> say "[PASSTHROUGH] There is no OpenXR interface; the room stays black"
    Just interface -> do
      accepted <- xrInterfaceSetEnvironmentBlendMode interface XRInterfaceEnvironmentBlendModeAlphaBlend
      mode <- xrInterfaceGetEnvironmentBlendMode interface
      if accepted
        then do
          viewport <- nodeGetViewport eyes
          forM_ viewport (`viewportSetTransparentBackground` True)
          say ("[PASSTHROUGH] The alpha blend mode is set (the mode is " ++ show mode ++ "); the background is see-through")
        else say ("[PASSTHROUGH] The runtime does not take the alpha blend mode (the mode stays " ++ show mode ++ "); the room stays black")

-- | The viewport which renders to the headset, with the origin and the camera.
buildHeadset :: Self -> GodotM XRCamera3D
buildHeadset root = do
  viewport <- newSubViewport
  nodeSetName viewport "VRViewport"
  subViewportSetUpdateMode viewport SubViewportUpdateModeAlways
  viewportSetUseXr viewport True
  -- The size is replaced by the one of the headset; the engine needs one anyway.
  subViewportSetSize viewport (Vector2i 100 100)
  addChild root viewport

  origin <- newXROrigin3D
  nodeSetName origin "XROrigin3D"
  addChild viewport origin
  eyes <- newXRCamera3D
  nodeSetName eyes "XRCamera3D"
  addChild origin eyes
  pure eyes

-- Smoke test ------------------------------------------------------------------

-- | Without a headset, checks that the nodes of the rig were built, then quits
-- with the verdict. The compositor needs a Vulkan renderer, which a run without
-- a window has not, so it is left out.
smoke :: Rig -> Self -> GodotM Rig
smoke rig root = do
  checks <- mapM check ["VRViewport/XROrigin3D/XRCamera3D", "PancakeCamera"]
  forM_ checks $ \(name, ok) -> say ("[SMOKE] " ++ (if ok then "ok: " else "FAILED: ") ++ name)
  let passed = all snd checks
  say (if passed then "[SMOKE] PASS" else "[SMOKE] FAIL")
  tree <- nodeGetTree root
  forM_ tree $ \found -> sceneTreeQuit found (if passed then 0 else 1)
  pure rig
  where
    check path = do
      found <- nodeHasNode root path
      pure ("has " ++ path, found)

addChild :: Obj (ObjectTag (NodeTag a)) -> Obj (ObjectTag (NodeTag b)) -> GodotM ()
addChild parent child = nodeAddChild parent child False NodeInternalModeDisabled

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []
