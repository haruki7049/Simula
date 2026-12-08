-- | A window in the room: a viewport, which is drawn like a screen, and a quad
-- which shows it.
--
-- The viewport holds a dummy content for now, a checkerboard with the title of
-- the window. Another content can be put in the viewport in its place.
module Simula.Surface
  ( newWindow,
    windowQuadPath,
    windowViewportPath,
    contentPath,
  )
where

import Control.Monad (forM_)
import Godot.ClassTypes (Control, MeshInstance3D, Node3D, NodeTag, SubViewport, asControl, asTexture2D)
import Godot.Classes.B (baseMaterial3DSetCullMode, baseMaterial3DSetShadingMode, baseMaterial3DSetTexture, baseMaterial3DSetTransparency)
import Godot.Classes.C (colorRectSetColor, controlAddThemeColorOverride, controlAddThemeFontSizeOverride, controlSetPosition, controlSetSize, newColorRect)
import Godot.Classes.G (geometryInstance3DSetMaterialOverride)
import Godot.Classes.L (labelSetHorizontalAlignment, labelSetText, labelSetVerticalAlignment, newLabel)
import Godot.Classes.M (meshInstance3DSetMesh, newMeshInstance3D)
import Godot.Classes.N (newNode3D, node3DSetPosition, node3DSetRotation, nodeAddChild, nodeSetName)
import Godot.Classes.P (planeMeshSetSize)
import Godot.Classes.Q (newQuadMesh)
import Godot.Classes.S (newStandardMaterial3D, newSubViewport, subViewportSetSize, subViewportSetUpdateMode)
import Godot.Classes.V (viewportGetTexture, viewportSetTransparentBackground)
import Godot.Core (Color (..), GodotM, Obj, ObjectTag, Vector2 (..), Vector2i (..), Vector3 (..))
import Godot.Enums.B
  ( BaseMaterial3DCullMode (..),
    BaseMaterial3DShadingMode (..),
    BaseMaterial3DTextureParam (..),
    BaseMaterial3DTransparency (..),
  )
import Godot.Enums.H (HorizontalAlignment (..))
import Godot.Enums.N (NodeInternalMode (..))
import Godot.Enums.S (SubViewportUpdateMode (..))
import Godot.Enums.V (VerticalAlignment (..))
import Simula.Window

-- | Where the parts of a window are, below the node of the window
windowViewportPath, windowQuadPath, contentPath :: String
windowViewportPath = "Viewport"
windowQuadPath = "Quad"
contentPath = "Viewport/Content"

-- | A window with the given number, at the given position and turned around the
-- vertical axis by the given angle. The caller adds it to the tree.
newWindow :: Int -> Vector3 -> Float -> GodotM Node3D
newWindow number position yaw = do
  root <- newNode3D
  nodeSetName root (windowName number)
  node3DSetPosition root position
  node3DSetRotation root (Vector3 0 yaw 0)

  viewport <- newSubViewport
  nodeSetName viewport windowViewportPath
  viewportSetTransparentBackground viewport True
  -- Redrawn every frame: the content will change by itself, and there is no one
  -- to tell the viewport when.
  subViewportSetUpdateMode viewport SubViewportUpdateModeAlways
  subViewportSetSize viewport (Vector2i (fromIntegral pixelWidth) (fromIntegral pixelHeight))
  addChild root viewport
  buildContent viewport number

  quad <- newQuad viewport
  nodeSetName quad windowQuadPath
  addChild root quad
  pure root

-- | The quad which shows the viewport. The picture is not lit, and is seen from
-- both sides.
newQuad :: SubViewport -> GodotM MeshInstance3D
newQuad viewport = do
  mesh <- newQuadMesh
  let (width, height) = quadSize pixelWidth pixelHeight pixelsPerMeter
  planeMeshSetSize mesh (Vector2 width height)
  instance' <- newMeshInstance3D
  meshInstance3DSetMesh instance' (Just mesh)
  material <- newStandardMaterial3D
  texture <- viewportGetTexture viewport
  baseMaterial3DSetTexture material BaseMaterial3DTextureParamAlbedo (asTexture2D <$> texture)
  baseMaterial3DSetShadingMode material BaseMaterial3DShadingModeUnshaded
  baseMaterial3DSetCullMode material BaseMaterial3DCullModeDisabled
  baseMaterial3DSetTransparency material BaseMaterial3DTransparencyAlpha
  geometryInstance3DSetMaterialOverride instance' (Just material)
  pure instance'

-- | The dummy content: the checkerboard and the title.
buildContent :: SubViewport -> Int -> GodotM ()
buildContent viewport number = do
  content <- newColorRect
  nodeSetName content "Content"
  colorRectSetColor content light
  place (asControl content) (Vector2 0 0) (Vector2 (fromIntegral pixelWidth) (fromIntegral pixelHeight))
  addChild viewport content

  let columns = 16
      rows = 9
      tileWidth = fromIntegral pixelWidth / fromIntegral columns
      tileHeight = fromIntegral pixelHeight / fromIntegral rows
  forM_ (filter tileDark (checkerTiles columns rows)) $ \tile -> do
    square <- newColorRect
    colorRectSetColor square dark
    place
      (asControl square)
      (Vector2 (tileWidth * fromIntegral (tileColumn tile)) (tileHeight * fromIntegral (tileRow tile)))
      (Vector2 tileWidth tileHeight)
    addChild content square

  title <- newLabel
  labelSetText title ("Window " ++ show number)
  controlAddThemeFontSizeOverride title "font_size" 160
  controlAddThemeColorOverride title "font_color" (Color 1 1 1 1)
  controlAddThemeColorOverride title "font_outline_color" (Color 0 0 0 1)
  labelSetHorizontalAlignment title HorizontalAlignmentCenter
  labelSetVerticalAlignment title VerticalAlignmentCenter
  place (asControl title) (Vector2 0 0) (Vector2 (fromIntegral pixelWidth) (fromIntegral pixelHeight))
  addChild content title
  where
    light = Color 0.85 0.87 0.9 1
    dark = Color 0.35 0.4 0.5 1

place :: Control -> Vector2 -> Vector2 -> GodotM ()
place control position size = do
  -- Neither call keeps the offsets of the anchors.
  controlSetPosition control position False
  controlSetSize control size False

addChild :: Obj (ObjectTag (NodeTag a)) -> Obj (ObjectTag (NodeTag b)) -> GodotM ()
addChild parent child = nodeAddChild parent child False NodeInternalModeDisabled
