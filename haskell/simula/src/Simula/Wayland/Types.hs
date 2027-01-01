-- | The types of the compositor of Simula (the server, what changes while it runs, and the
-- windows) and what reads and writes them, apart from "Simula.Wayland" so that the parts of the
-- compositor can have modules of their own and still use them.
module Simula.Wayland.Types
  ( Server (..),
    State (..),
    Live (..),
    Window (..),
    Kind (..),
    Shown (..),
    View (..),
    Fence (..),
    Grab (..),
    WindowId,
    viewLogical,
    newWindow,
    getLive,
    reconfigure,
    readState,
    say,
    readWindowCode,
    newWindowMaterial,
    windowCount,
    on,
    measure,
    notePerf,
    isDragIcon,
    windowOfXwayland,
    outputWidth,
    outputHeight,
    modifyState,
    findWindow,
    withWindow,
    modifyWindow,
    takeFromWindow,
  )
where

import Control.Monad (forM_)
import Data.List
  ( find,
  )
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Word
  ( Word32,
    Word64,
  )
import Foreign.Ptr
  ( Ptr,
  )
import GHC.Clock (getMonotonicTimeNSec)
import Godot.ClassTypes
  ( Camera3D,
    MeshInstance3D,
    Node3D,
    Node3DTag,
    NodeTag,
    QuadMesh,
    Shader,
    ShaderMaterial,
    Texture2DRD,
  )
import Godot.Classes.S (newShaderMaterial, shaderMaterialSetShader)
import Godot.Core
  ( GodotM,
    MonadIO (..),
    Obj,
    ObjectTag,
  )
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (..))
import Libinput
  ( Libinput,
  )
import Simula.Bench
  ( Progress,
  )
import Simula.Keybinding
  ( Binding,
    Button (..),
    HoldBehavior (..),
    KeyState,
  )
import Simula.Wayland.Clipboard (Clipboard)
import Simula.Wayland.Hooks (Hooks)
import Simula.Wayland.InputMethod qualified as IME
import Simula.Wayland.Perf
  ( Perf,
  )
import Simula.Wayland.Present
  ( Imported,
    Presenter,
    Ring,
  )
import Simula.Wayland.Script (Script)
import UnliftIO.IORef
  ( IORef,
    atomicModifyIORef',
    modifyIORef',
    readIORef,
    writeIORef,
  )
import Wlroots.Buffer
  ( Buffer,
  )
import Wlroots.Compositor
  ( Subsurface,
    Surface,
  )
import Wlroots.InputMethod
  ( InputPopup,
  )
import Wlroots.LayerShell
  ( Layer,
    LayerSurface,
  )
import Wlroots.Output
  ( Backend,
  )
import Wlroots.Seat
  ( Keyboard,
    Seat,
  )
import Wlroots.ShortcutsInhibit
  ( Shortcuts,
  )
import Wlroots.Wayland
  ( Display,
    EventLoop,
    FdSource,
    Listener,
    Signal,
    listen,
  )
import Wlroots.XdgShell
  ( Popup,
    Toplevel,
  )
import Wlroots.Xwayland
  ( Xwayland,
    XwaylandSurface,
  )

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
  { -- | The windows, the oldest first
    windows :: [Window],
    nextId :: WindowId,
    -- | The window with the keyboard focus
    focused :: Maybe WindowId,
    -- | The windows which have had it, the latest first
    focusHistory :: [WindowId],
    -- | The window with the pointer
    hovered :: Maybe WindowId,
    -- | Milliseconds since the node was ready
    clock :: Word32
  }

-- | What the configuration says which the compositor takes again when the file is read again.
data Live = Live
  { -- | The directory which the programs which are started begin in
    liveDirectory :: FilePath,
    -- | The names of the variables of the environment which the programs which are started do not get
    liveHidden :: [String],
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
    -- | The file whose lines are keys to hand over as a keyboard would (inject-keys in SIMULA_DEBUG,
    -- see "Simula.Wayland.Inject"), and how many of its lines have been handed over. Nothing without it.
    injectedKeys :: Maybe (FilePath, IORef Int),
    -- | The path which a picture of the game is saved by every two seconds (screenshot in SIMULA_DEBUG),
    -- and when the last was saved, in milliseconds of the clock. Nothing without it.
    screenshots :: Maybe (FilePath, IORef Int),
    -- | The X server and the window manager of the X11 clients. Nothing when the configuration
    -- turns them off, or they could not be made.
    xwayland :: Maybe (Ptr Xwayland),
    -- | What @DISPLAY@ is for the clients which are started, if there is an X server
    xwaylandDisplay :: Maybe String,
    -- | What ties the clients with text fields to the input method (see "Simula.Wayland.InputMethod").
    -- Made once the server is, as it makes windows of the popups of the input method.
    inputMethod :: IORef (Maybe IME.Relay),
    -- | The copies which are carried between the clients and the PC (see "Simula.Wayland.Selection")
    clipboard :: IORef Clipboard,
    -- | What the debugging entry @button@ has yet to do (see "Simula.Wayland.Script")
    script :: IORef Script,
    -- | What obeys the shells, the copies and the drags of the clients, and hears of the windows of
    -- the X11 clients and of the X server being ready, which is stopped before
    -- anything is destroyed (@stopServer@ of "Simula.Wayland")
    listeners :: IORef [Listener],
    -- | The modifiers which are held, and the keys of the compositor which are down
    keys :: IORef KeyState,
    -- | The buttons of the pointer which are down
    heldButtons :: IORef (Set Button),
    -- | The clicks whose button has not been let go of yet: the button, the clock when it went down and
    -- the monotonic time in nanoseconds when it did (see @clickButton@ of "Simula.Wayland")
    pendingClicks :: IORef [(Button, Word32, Word64)],
    -- | The monotonic time in nanoseconds of the last press or release of a click, while the clients are
    -- told that no modifier is held (see @letGoOfClicks@ of "Simula.Wayland")
    hiddenModifiers :: IORef (Maybe Word64),
    -- | Whether a drag was going on when the pointer was last looked at (see "Simula.Wayland.Drag")
    dragging :: IORef Bool,
    -- | Whether the GPU of Godot has taken the DMA-BUFs so far. When it has not,
    -- they are copied through the CPU.
    importWorks :: IORef Bool,
    -- | Whether the mouse is captured, so that it can be used with the window of the
    -- game out of sight
    captured :: IORef Bool,
    -- | The window which the pointer holds, to move it
    grab :: IORef (Maybe Grab),
    -- | Where in the window under it the pointer was when the client heard of it last,
    -- in pixels, so that a client is told of a move and not of every frame
    pointerAt :: IORef (Double, Double),
    -- | What is listened to on every window of an X11 client, from the moment it is heard of
    -- (it has no Wayland surface to make a window of until it is associated with one; see
    -- "Simula.Wayland.Hooks")
    xwaylandHooks :: IORef (Hooks (Ptr XwaylandSurface) Listener),
    state :: IORef State
  }

say :: String -> GodotM ()
say text = gdPrint (VariantString text) []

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

isDragIcon :: Window -> Bool
isDragIcon window = case windowKind window of
  KindDragIcon -> True
  _ -> False

-- | The window of the room which shows the X11 window, if it has one.
windowOfXwayland :: [Window] -> Ptr XwaylandSurface -> Maybe Window
windowOfXwayland ws xsurface = find (\x -> case windowKind x of KindXwayland found -> found == xsurface; _ -> False) ws

-- | The size in units of the output, which tells the clients how large the screen
-- is. Nothing is drawn on it. Its size in pixels is that many more by the scale of
-- the output (see 'outputPixels'), so that the units, which what is put in the room
-- goes by, are the same whatever the scale is.
outputWidth, outputHeight :: Int
outputWidth = 1920
outputHeight = 1080

-- | Listens to a signal which carries nothing.
on :: GodotM (Ptr (Signal a)) -> GodotM () -> GodotM Listener
on source action = source >>= \signal -> listen signal (\(_ :: Ptr a) -> action)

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

-- | The number of the windows of clients which are shown. The popups and the
-- subsurfaces on them are not counted.
windowCount :: Server -> GodotM Int
windowCount w = length . filter (\x -> isJust (windowShown x) && isNothing (windowParent x)) . windows <$> readState w

readWindowCode :: Server -> GodotM Shader
readWindowCode = pure . windowCode

-- | A material of its own for a window, as each sets its own parameters.
newWindowMaterial :: Shader -> GodotM ShaderMaterial
newWindowMaterial code = do
  material <- newShaderMaterial
  shaderMaterialSetShader material (Just code)
  pure material
