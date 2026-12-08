-- | The @Simula@ node: it greets with a label, assembles the word HELLO out
-- of polygons and lets it echo across the screen.
--
-- What to show is computed by pure functions, in the second half of the module.
-- The actions of the first half read and write the state and call the engine.
module Game
  ( tenpo,
  )
where

import Control.Monad (forM, forM_, void)
import Data.Int (Int64)
import Game.Internal
import Godot.Builtin.P (packedVector2ArrayNew, packedVector2ArrayPushBack)
import Godot.Class (ClassSpec (..), Lifecycle (AtReady), Ref, extensionClass, getState, modifyState, virtual)
import Godot.ClassTags (node2DClass)
import Godot.ClassTypes (Control, Label, Node, Node2D, Polygon2D, Tween, asControl, asNode, asObject)
import Godot.Classes.C
  ( canvasItemDrawArc,
    canvasItemDrawCircle,
    canvasItemDrawLine,
    canvasItemDrawRect,
    canvasItemGetViewportRect,
    canvasItemQueueRedraw,
    canvasItemSetModulate,
    controlAddThemeColorOverride,
    controlAddThemeFontSizeOverride,
    controlSetPivotOffset,
    controlSetPosition,
    controlSetScale,
    controlSetSize,
  )
import Godot.Classes.D
  ( displayServerGetName,
    displayServerSingleton,
    displayServerWindowSetTitle,
  )
import Godot.Classes.E (engineGetFramesPerSecond, engineSingleton)
import Godot.Classes.L (labelSetHorizontalAlignment, labelSetText, newLabel)
import Godot.Classes.N
  ( node2DSetPosition,
    node2DSetRotation,
    node2DSetScale,
    nodeAddChild,
    nodeCreateTween,
    nodeGetChildCount,
    nodeGetTree,
    nodeSetName,
  )
import Godot.Classes.O (osGetName, osGetProcessorCount, osSingleton)
import Godot.Classes.P
  ( newPolygon2D,
    polygon2DSetAntialiased,
    polygon2DSetColor,
    polygon2DSetPolygon,
    propertyTweenerSetDelay,
    propertyTweenerSetEase,
    propertyTweenerSetTrans,
  )
import Godot.Classes.R
  ( renderingServerSetDefaultClearColor,
    renderingServerSingleton,
  )
import Godot.Classes.S (sceneTreeCreateTimer)
import Godot.Classes.T (tweenSetParallel, tweenTweenProperty)
import Godot.Core (Color (..), GodotM, Rect2 (..), Vector2 (..))
import Godot.Enums.H (HorizontalAlignment (..))
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Enums.T (TweenEaseType (..), TweenTransitionType (..))
import Godot.Signals.S (sceneTreeTimerSignalTimeout)
import Godot.Task (await, noArguments, startTask)
import Godot.Utility (gdPrint, gdRandfRange, gdRandomize)
import Godot.Variant (Variant (VariantString, VariantVector2))
import Godot.Virtuals.C (canvasItemVirtualDraw)
import Godot.Virtuals.N (nodeVirtualProcess)

-- State -----------------------------------------------------------------------

-- | State of one @Simula@ node: what @_ready@ has built, and the time which
-- has passed since.
data Simula = Simula
  { self :: Node2D,
    scene :: Scene,
    clock :: Clock
  }

-- | What @_ready@ builds.
data Scene = Scene
  { screen :: Vector2,
    blockSize :: Float,
    blocks :: [Block],
    title :: Label
  }

data Block = Block
  { blockNode :: Polygon2D,
    blockPlacement :: Placement
  }

-- | The class registered as @Simula@, derived from @Node2D@. The argument is
-- the version string of the running engine.
tenpo :: String -> ClassSpec Simula
tenpo version =
  ClassSpec
    { thisClass = extensionClass "Simula" node2DClass id,
      lifecycle = AtReady (ready version),
      virtuals =
        [ virtual nodeVirtualProcess process,
          virtual canvasItemVirtualDraw draw
        ],
      methods = [],
      signals = []
    }

-- Virtual methods -------------------------------------------------------------

ready :: String -> Node2D -> GodotM Simula
ready version root = do
  gdRandomize
  displayServer <- displayServerSingleton
  -- The window 0 is the main one.
  displayServerWindowSetTitle displayServer "simula: Simula from Haskell" 0
  renderingServer <- renderingServerSingleton
  renderingServerSetDefaultClearColor renderingServer backgroundColor

  Rect2 _ size@(Vector2 width _) <- canvasItemGetViewportRect root

  heading <- addLabel (asNode root) "Hello, Godot! (from Haskell)" 48 headingColor
  placeControl (asControl heading) (headingRect size)
  controlSetPivotOffset heading (Vector2 (width / 2) 36)

  let (side, placements) = layoutWord size word
  built <- forM (zip [0 ..] placements) $ \(index, placement) -> do
    node <- newBlock side
    nodeSetName node (blockName index)
    start <- randomPoint size
    node2DSetPosition node start
    addChild (asNode root) (asNode node)
    pure (Block node placement)

  assemble root built

  os <- osSingleton
  osName <- osGetName os
  cpus <- osGetProcessorCount os
  display <- displayServerGetName displayServer
  let details = describe version osName cpus display (length built)
  footer <- addLabel (asNode root) (footerText details) 18 footerColor
  placeControl (asControl footer) (footerRect size)

  children <- nodeGetChildCount root False
  say (readyMessage children)
  mapM_ say details
  startTask root (echoes root 1)

  pure (Simula root (Scene size side built heading) (Clock 0))

process :: Ref Simula -> Double -> GodotM ()
process ref delta = do
  state <- getState ref
  let current = scene state
      next = tick delta (clock state)
      now = elapsed next

  forM_ (blocks current) $ \block ->
    applyPose (blockNode block) (blockPose now (column (blockPlacement block)))

  let (titleScale, titleColor) = titlePulse now
  controlSetScale (title current) titleScale
  canvasItemSetModulate (title current) titleColor

  modifyState ref (\h -> h {clock = next})
  canvasItemQueueRedraw (self state)

-- | Prints an echo message every 'echoInterval' seconds, numbered from the given
-- number. The task waits for a timer of the tree and ends with the node.
echoes :: Node2D -> Int -> GodotM ()
echoes root number = do
  tree <- nodeGetTree root
  timer <- maybe (pure Nothing) (\found -> sceneTreeCreateTimer found echoInterval True False False) tree
  forM_ timer $ \due -> do
    await due sceneTreeTimerSignalTimeout noArguments
    engine <- engineSingleton
    fps <- engineGetFramesPerSecond engine
    say (echoMessage number fps)
    echoes root (number + 1)

-- | Draws behind the children.
draw :: Ref Simula -> GodotM ()
draw ref = do
  state <- getState ref
  let current = scene state
  mapM_ (render (self state)) (scenery (elapsed (clock state)) (screen current) (blockSize current) (map blockPlacement (blocks current)))

-- Calls into the engine -------------------------------------------------------

-- | Prints a line to the terminal and to the output panel of the editor.
say :: String -> GodotM ()
say text = gdPrint (VariantString text) []

addChild :: Node -> Node -> GodotM ()
addChild parent child =
  -- Without a readable name, and not as an internal node
  nodeAddChild parent (Just child) False NodeInternalModeDisabled

-- | A centered label, added to the node.
addLabel :: Node -> String -> Int64 -> Color -> GodotM Label
addLabel parent text fontSize color = do
  label <- newLabel
  labelSetText label text
  controlAddThemeFontSizeOverride label "font_size" fontSize
  controlAddThemeColorOverride label "font_color" color
  labelSetHorizontalAlignment label HorizontalAlignmentCenter
  addChild parent (asNode label)
  pure label

placeControl :: Control -> Rect2 -> GodotM ()
placeControl control (Rect2 position size) = do
  -- Neither call keeps the offsets of the anchors.
  controlSetPosition control position False
  controlSetSize control size False

-- | A square polygon centered on its own position.
newBlock :: Float -> GodotM Polygon2D
newBlock side = do
  node <- newPolygon2D
  points <- packedVector2ArrayNew
  mapM_ (packedVector2ArrayPushBack points) (blockOutline side)
  polygon2DSetPolygon node points
  polygon2DSetAntialiased node True
  pure node

-- | Moves every block to its place in the word with a tween bound to the node.
assemble :: Node2D -> [Block] -> GodotM ()
assemble node built = do
  made <- nodeCreateTween node
  -- All tweeners run at the same time.
  forM_ made $ \tween -> do
    _ <- tweenSetParallel tween True
    forM_ built $ \block -> do
      let placement = blockPlacement block
      tweenPosition tween (blockNode block) (home placement) 1.4 (assemblyDelay placement)

-- | Moves a @Node2D@ to the target, overshooting a little before it settles.
tweenPosition ::
  -- | The tween
  Tween ->
  -- | The node to move
  Polygon2D ->
  Vector2 ->
  -- | Duration in seconds
  Double ->
  -- | Delay in seconds
  Double ->
  GodotM ()
tweenPosition tween node target duration delay = do
  made <-
    tweenTweenProperty tween (Just (asObject node)) "position" (VariantVector2 target) duration
  forM_ made $ \tweener -> do
    -- Each setter returns the tweener again.
    _ <- propertyTweenerSetTrans tweener TweenTransitionTypeBack
    _ <- propertyTweenerSetEase tweener TweenEaseTypeOut
    void (propertyTweenerSetDelay tweener delay)

randomPoint :: Vector2 -> GodotM Vector2
randomPoint (Vector2 width height) = do
  x <- gdRandfRange 0 (realToFrac width)
  y <- gdRandfRange 0 (realToFrac height)
  pure (Vector2 (realToFrac x) (realToFrac y))

applyPose :: Polygon2D -> Pose -> GodotM ()
applyPose node pose = do
  polygon2DSetColor node (poseColor pose)
  node2DSetScale node (Vector2 (poseScale pose) (poseScale pose))
  node2DSetRotation node (poseRotation pose)

-- | Draws one shape. Only valid while the item is being drawn (@_draw@).
render :: Node2D -> Shape -> GodotM ()
render item shape =
  case shape of
    -- An antialiased full circle of 96 points
    Ring center radius color ->
      canvasItemDrawArc item center radius 0 (2 * pi) 96 color 3 True
    -- Filled, with the default width, not antialiased
    Square area color ->
      canvasItemDrawRect item area color True (-1) False
    -- Antialiased
    Segment from to color ->
      canvasItemDrawLine item from to color 2 True
    -- Filled and antialiased, with the default width
    Dot center color ->
      canvasItemDrawCircle item center 4 color True (-1) True
