-- | Where a window is put in the room: in front of the player when it opens, at the pointer for the
-- icon of a drag, on the window it sits on for a popup or a subsurface, and behind the head for what
-- follows it.
module Simula.Wayland.Placement
  ( placeDragIcon,
    placeDragIcons,
    placeInFront,
    headTarget,
    headTargetAt,
    followHeads,
    placeOnParent,
  )
where

import Control.Monad
  ( filterM,
    forM_,
    unless,
  )
import Godot.ClassTypes
  ( Node3D,
  )
import Godot.Classes.N
  ( node3DGetGlobalTransform,
    node3DGetPosition,
    node3DGetRotation,
    node3DSetGlobalPosition,
    node3DSetPosition,
    node3DSetRotation,
    node3DSetVisible,
    nodeAddChild,
  )
import Godot.Core
  ( Basis (..),
    GodotM,
    Transform3D (..),
    Vector3 (..),
  )
import Godot.Enums.N (NodeInternalMode (..))
import Simula.Wayland.Kinds
  ( followsHead,
    offsetOnParent,
  )
import Simula.Wayland.Stack
  ( layerOffset,
  )
import Simula.Wayland.Types
  ( Kind (..),
    Live (..),
    Server (..),
    Shown (..),
    State (..),
    Window (..),
    findWindow,
    getLive,
    isDragIcon,
    modifyWindow,
    readState,
    viewLogical,
    windowCount,
  )
import Simula.Window
  ( approach,
    approachAngle,
    childCenter,
    facingHead,
    followRate,
    forwardOf,
    headAxes,
    layerDepth,
    pixelsPerMeter,
    placeAhead,
    spawnDistance,
    spreadAngle,
    turnAround,
    viewHeight,
    viewWidth,
  )
import Wlroots.LayerShell
  ( layerSurfaceAnchors,
  )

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
