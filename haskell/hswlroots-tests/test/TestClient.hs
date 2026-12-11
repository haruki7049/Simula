{-# LANGUAGE ForeignFunctionInterface #-}

-- | A Wayland client for the tests, which runs in a thread of its own (see
-- @cbits/test_client.c@). The test tells it what to do, and reads what it has heard.
module TestClient
  ( Client,
    startClient,
    stopClient,
    WindowSpec (..),
    defaultWindow,
    openWindow,
    addSubsurface,
    openPopup,
    damageWindow,
    closeWindow,
    dropSubsurface,
    ClientState (..),
    clientState,
  )
where

import Data.Maybe (fromMaybe)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CDouble (..), CInt (..))
import Foreign.Marshal.Array (allocaArray, peekArray, withArray)
import Foreign.Ptr (Ptr, nullPtr)

-- | @struct client@
data Client

foreign import ccall unsafe "client_start"
  c_start :: CString -> IO (Ptr Client)

foreign import ccall unsafe "client_post"
  c_post :: Ptr Client -> CInt -> Ptr CInt -> CString -> CString -> IO ()

foreign import ccall unsafe "client_state"
  c_state :: Ptr Client -> Ptr CInt -> Ptr CDouble -> IO ()

-- Safe: it waits for the thread of the client to end.
foreign import ccall safe "client_stop"
  c_stop :: Ptr Client -> IO ()

-- | Connects to the display with the name, and starts the thread of the client.
startClient :: String -> IO (Ptr Client)
startClient socket = do
  client <- withCString socket c_start
  if client == nullPtr then ioError (userError ("could not connect to " ++ socket)) else pure client

-- | Disconnects, which destroys everything which the client made.
stopClient :: Ptr Client -> IO ()
stopClient = c_stop

post :: Ptr Client -> CInt -> [Int] -> String -> String -> IO ()
post client command numbers first second =
  withArray (map fromIntegral (take 12 (numbers ++ repeat 0))) $ \args ->
    withCString first $ \a -> withCString second $ \b -> c_post client command args a b

-- | A window of one color. The box which the client says is the window, inside of
-- its surface, is the geometry.
data WindowSpec = WindowSpec
  { windowAppId :: String,
    windowTitle :: String,
    -- | The size of the buffer in pixels
    windowSize :: (Int, Int),
    -- | The position and the size of the window in the surface
    windowGeometry :: (Int, Int, Int, Int),
    -- | The color as @0xAARRGGBB@
    windowColor :: Int,
    -- | Whether the format has no alpha (XRGB8888)
    windowOpaque :: Bool,
    -- | The scale of the buffer (@wl_surface.set_buffer_scale@): how many pixels of
    -- the buffer make one unit of the surface. The size of the buffer is still in
    -- pixels, so a window of 100 by 50 units at scale 2 has a buffer of 200 by 100.
    windowScale :: Int,
    -- | The size in units which the window is given with @wp_viewport@, whatever the size of
    -- its buffer is. Nothing for none.
    windowViewport :: Maybe (Int, Int)
  }

defaultWindow :: WindowSpec
defaultWindow =
  WindowSpec
    { windowAppId = "org.example.app",
      windowTitle = "Example",
      windowSize = (200, 100),
      windowGeometry = (10, 20, 150, 60),
      windowColor = 0xff112233,
      windowOpaque = False,
      windowScale = 1,
      windowViewport = Nothing
    }

-- | Creates a window. It gets its buffer once the compositor has configured it.
openWindow :: Ptr Client -> WindowSpec -> IO ()
openWindow client spec =
  post client 0 [bw, bh, gx, gy, gw, gh, windowColor spec, if windowOpaque spec then 1 else 0, windowScale spec, destinationWidth, destinationHeight] (windowAppId spec) (windowTitle spec)
  where
    (destinationWidth, destinationHeight) = fromMaybe (0, 0) (windowViewport spec)
    (bw, bh) = windowSize spec
    (gx, gy, gw, gh) = windowGeometry spec

-- | Puts a subsurface of one color on the window, at the position.
addSubsurface :: Ptr Client -> (Int, Int) -> (Int, Int) -> Int -> IO ()
addSubsurface client (x, y) (width, height) color = post client 1 [x, y, width, height, color] "" ""

-- | Opens a popup of one color: its anchor rectangle in the parent, its size, the
-- offset from the middle of the anchor, the color and whether the parent is the
-- first popup instead of the window.
openPopup :: Ptr Client -> (Int, Int, Int, Int) -> (Int, Int) -> (Int, Int) -> Int -> Bool -> IO ()
openPopup client (ax, ay, aw, ah) (width, height) (ox, oy) color ofPopup =
  post client 2 [ax, ay, aw, ah, width, height, ox, oy, color, if ofPopup then 1 else 0] "" ""

-- | Commits a new buffer of the same size, in one color with a box of another,
-- and says that the box is damaged.
damageWindow :: Ptr Client -> (Int, Int, Int, Int) -> Int -> Int -> IO ()
damageWindow client (x, y, width, height) background boxColor =
  post client 3 [x, y, width, height, background, boxColor] "" ""

-- | Destroys the window.
closeWindow :: Ptr Client -> IO ()
closeWindow client = post client 4 [] "" ""

-- | Destroys the subsurface which was added last.
dropSubsurface :: Ptr Client -> IO ()
dropSubsurface client = post client 5 [] "" ""

-- | What the client has heard.
data ClientState = ClientState
  { -- | The size of the last configure of the window
    stateConfigureSize :: (Int, Int),
    stateActivated :: Bool,
    stateCloseRequested :: Bool,
    statePointerEntered :: Bool,
    -- | The code of the last button and whether it was pressed
    stateButton :: (Int, Bool),
    stateAxisEvents :: Int,
    -- | The code of the last key and whether it was pressed
    stateKey :: (Int, Bool),
    stateKeyboardEntered :: Bool,
    stateConfigures :: Int,
    statePointerMotions :: Int,
    statePopupsConfigured :: Int,
    stateFrames :: Int,
    statePointer :: (Double, Double),
    stateAxisValue :: Double,
    -- | The modifiers which the keyboard says are held, as xkb has them (4 is Control)
    stateModifiers :: Int,
    -- | The scale which the output has told of, and the size in pixels of its current
    -- mode (0 by 0 before it has told), and how many times it has said that it is done
    stateOutputScale :: Int,
    stateOutputSize :: (Int, Int),
    stateOutputDone :: Int
  }
  deriving (Eq, Show)

-- | The number of integers which @client_state@ writes
stateCount :: Int
stateCount = 20

clientState :: Ptr Client -> IO ClientState
clientState client = allocaArray stateCount $ \numbers -> allocaArray 3 $ \values -> do
  c_state client numbers values
  n <- map fromIntegral <$> peekArray stateCount numbers :: IO [Int]
  v <- map (\(CDouble d) -> d) <$> peekArray 3 values
  pure $ case (n, v) of
    ([w, h, activated, closed, entered, button, buttonState, axisEvents, key, keyState, keyboard, configures, motions, popups, frames, modifiers, outputScale, outputWidth, outputHeight, outputDone], [px, py, axis]) ->
      ClientState (w, h) (activated /= 0) (closed /= 0) (entered /= 0) (button, buttonState /= 0) axisEvents (key, keyState /= 0) (keyboard /= 0) configures motions popups frames (px, py) axis modifiers outputScale (outputWidth, outputHeight) outputDone
    _ -> error "clientState: unexpected shape"
