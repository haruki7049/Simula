-- | The @Simula@ node: the root of the game.
--
-- Like the original, it starts OpenXR, builds the headset rig inside a viewport
-- of its own, and adds a desktop camera which takes the point of view of the
-- headset, so that the window of the desktop shows what the player sees.
module Simula
  ( simula,
  )
where

import Control.Monad (forM_, join, when)
import Control.Monad.IO.Class (liftIO)
import Godot.Cast (castTo)
import Godot.Class (ClassSpec (..), Lifecycle (AtReady), Ref, extensionClass, getState, putState, virtual)
import Godot.ClassTags (inputEventKeyClass, node3DClass)
import Godot.ClassTypes (Camera3D, InputEvent, Node3DTag, NodeTag, XRCamera3D, asNode3D)
import Godot.Classes.C (camera3DMakeCurrent, newCamera3D)
import Godot.Classes.D (displayServerSingleton, displayServerWindowSetTitle, displayServerWindowSetVsyncMode)
import Godot.Classes.E (engineSetMaxFps, engineSingleton)
import Godot.Classes.I (inputEventIsEcho, inputEventIsPressed, inputEventKeyGetKeycode)
import Godot.Classes.N
  ( node3DGetGlobalPosition,
    node3DGetGlobalTransform,
    node3DSetGlobalTransform,
    node3DSetRotation,
    nodeAddChild,
    nodeGetNodeOrNull,
    nodeGetTree,
    nodeHasNode,
    nodeQueueFree,
    nodeRemoveChild,
    nodeSetName,
  )
import Godot.Classes.S (newSubViewport, sceneTreeQuit, subViewportSetSize, subViewportSetUpdateMode)
import Godot.Classes.V (viewportSetUseXr)
import Godot.Classes.X
  ( newXRCamera3D,
    newXROrigin3D,
    xrInterfaceInitialize,
    xrServerFindInterface,
    xrServerSingleton,
  )
import Godot.Core (Basis (..), GodotM, Obj, ObjectTag, Transform3D (..), Vector2i (..), Vector3 (..))
import Godot.Enums.D (DisplayServerVSyncMode (..))
import Godot.Enums.K (Key (..))
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Enums.S (SubViewportUpdateMode (..))
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantString))
import Godot.Virtuals.N (nodeVirtualProcess, nodeVirtualUnhandledInput)
import Simula.Launch (Launch (..), decide)
import Simula.Surface (contentPath, newWindow, windowQuadPath)
import Simula.Window
import System.Environment (lookupEnv)

-- | What @_ready@ builds, and what changes while the game runs.
data Rig = Rig
  { self :: Self,
    -- | The camera of the desktop window
    pancake :: Camera3D,
    -- | The camera which the headset moves; absent without VR
    headset :: Maybe XRCamera3D,
    -- | The windows which are open
    windows :: Registry
  }

type Self = Obj (ObjectTag (NodeTag (Node3DTag ())))

-- | The class registered as @Simula@, derived from @Node3D@.
simula :: ClassSpec Rig
simula =
  ClassSpec
    { thisClass = extensionClass "Simula" node3DClass asNode3D,
      lifecycle = AtReady ready,
      virtuals = [virtual nodeVirtualProcess process, virtual nodeVirtualUnhandledInput onInput],
      methods = [],
      signals = []
    }

ready :: Self -> GodotM Rig
ready root = do
  launch <-
    liftIO $
      decide <$> lookupEnv "SIMULA_SMOKE" <*> lookupEnv "RUNNING_UNDER_RR" <*> lookupEnv "DEBUG"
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
  let built = Rig root camera rig emptyRegistry
  case launch of
    Smoke -> smoke built
    _ -> pure built

process :: Ref Rig -> Double -> GodotM ()
process ref _delta = do
  rig <- getState ref
  -- Take the point of view of the headset, if it exists.
  forM_ (headset rig) $ \eyes -> do
    transform <- node3DGetGlobalTransform eyes
    node3DSetGlobalTransform (pancake rig) transform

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

-- Windows ---------------------------------------------------------------------

-- | @N@ opens a window in front of the player, @Delete@ closes the newest one.
-- Only the physical keyboard of the PC does it, and only while the window of
-- the game has the focus.
onInput :: Ref Rig -> InputEvent -> GodotM ()
onInput ref event = do
  key <- castTo inputEventKeyClass event
  forM_ key $ \pressedKey -> do
    pressed <- inputEventIsPressed pressedKey
    echo <- inputEventIsEcho pressedKey
    code <- inputEventKeyGetKeycode pressedKey
    when (pressed && not echo) $ do
      rig <- getState ref
      case code of
        KeyN -> openWindow rig >>= putState ref
        KeyDelete -> closeWindow rig >>= putState ref
        _ -> pure ()

-- | Puts a new window in front of the player.
openWindow :: Rig -> GodotM Rig
openWindow rig = do
  transform <- node3DGetGlobalTransform (pancake rig)
  let Basis rowX rowY rowZ = transform3DBasis transform
      (position, yaw) = placeAhead (transform3DOrigin transform) (forwardOf rowX rowY rowZ) spawnDistance
      (number, registry) = spawn (windows rig)
  window <- newWindow number position yaw
  addChild (self rig) window
  say ("[WINDOW] Opened " ++ windowName number ++ ".")
  pure rig {windows = registry}

-- | Removes the newest window, if there is one.
closeWindow :: Rig -> GodotM Rig
closeWindow rig = do
  let (closed, registry) = closeLast (windows rig)
  forM_ closed $ \number -> do
    found <- nodeGetNodeOrNull (self rig) (windowName number)
    forM_ found $ \window -> do
      -- Gone from the tree at once; freed when the frame ends.
      nodeRemoveChild (self rig) window
      nodeQueueFree window
    say ("[WINDOW] Closed " ++ windowName number ++ ".")
  pure rig {windows = registry}

-- Smoke test ------------------------------------------------------------------

-- | Without a headset, opens and closes windows as the keys do, checks the
-- nodes, and quits with the verdict.
smoke :: Rig -> GodotM Rig
smoke rig = do
  first <- openWindow rig
  -- A quarter turn to the left: the camera looks along -X from now on.
  node3DSetRotation (pancake rig) (Vector3 0 (pi / 2) 0)
  second <- openWindow first
  opened <- mapM (check True) (rigNodes ++ windowNodes)
  ahead <- sequence [position "Window1" (Vector3 0 0 (-1.5)), position "Window2" (Vector3 (-1.5) 0 0)]
  third <- closeWindow second
  closed <- check False "Window2"
  kept <- mapM (check True) ["Window1", "Window1/Quad"]
  let checks = opened ++ ahead ++ [closed] ++ kept ++ [("the registry holds window 1", openWindows (windows third) == [1])]
  forM_ checks $ \(name, ok) -> say ("[SMOKE] " ++ (if ok then "ok: " else "FAILED: ") ++ name)
  let passed = all snd checks
  say (if passed then "[SMOKE] PASS" else "[SMOKE] FAIL")
  tree <- nodeGetTree (self rig)
  forM_ tree $ \found -> sceneTreeQuit found (if passed then 0 else 1)
  pure third
  where
    rigNodes = ["VRViewport/XROrigin3D/XRCamera3D", "PancakeCamera"]
    windowNodes = [windowName number ++ "/" ++ path | number <- [1, 2], path <- [windowQuadPath, contentPath]]
    -- Whether the window is at the place, up to a millimeter
    position path (Vector3 x y z) = do
      found <- nodeGetNodeOrNull (self rig) path
      at <- traverse (castTo node3DClass) found
      case join at of
        Nothing -> pure (path ++ " is at the place", False)
        Just window -> do
          Vector3 px py pz <- node3DGetGlobalPosition window
          pure (path ++ " is at the place", all (< 0.001) [abs (px - x), abs (py - y), abs (pz - z)])
    -- Whether the node is there, or is not, as wanted
    check wanted path = do
      found <- nodeHasNode (self rig) path
      pure ((if wanted then "has " else "has no ") ++ path, found == wanted)

addChild :: Obj (ObjectTag (NodeTag a)) -> Obj (ObjectTag (NodeTag b)) -> GodotM ()
addChild parent child = nodeAddChild parent child False NodeInternalModeDisabled

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []
