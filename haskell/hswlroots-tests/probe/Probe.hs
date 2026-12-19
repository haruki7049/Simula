-- | A compositor which shows nothing and tells what its clients do, to try the
-- bindings with real clients. It is not a test: start it, point a client to the
-- socket it prints, and read what it says.
--
-- > cabal run hswlroots-probe -- 20
-- > WAYLAND_DISPLAY=wayland-1 foot
--
-- The argument is how many seconds to run for.
module Main (main) where

import Control.Monad (forM_, unless, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (listToMaybe)
import Data.Word (Word32)
import Foreign.Ptr (Ptr, nullPtr)
import System.Environment (getArgs)
import System.IO (BufferMode (..), hSetBuffering, stdout)
import Wlroots.Buffer (shmCreate)
import Wlroots.Compositor
  ( Surface,
    compositorCreate,
    dataDeviceManagerCreate,
    subcompositorCreate,
    subsurfacePosition,
    subsurfaceSurface,
    surfaceCommit,
    surfaceDestroy,
    surfaceNewSubsurface,
    surfaceTree,
  )
import Wlroots.Output
  ( backendDestroy,
    backendStart,
    headlessBackendCreate,
    outputCreate,
  )
import Wlroots.Seat
  ( Capability (HasKeyboard, HasPointer),
    CursorRequest,
    Seat,
    cursorRequestAllowed,
    cursorRequestHotspot,
    cursorRequestSurface,
    keyboardCreate,
    keyboardDestroy,
    pointerNotifyButton,
    pointerNotifyEnter,
    pointerNotifyFrame,
    pointerNotifyMotion,
    seatCreate,
    seatRequestSetCursor,
    seatSetCapabilities,
  )
import Wlroots.Wayland
  ( Listener,
    Signal,
    displayAddSocketAuto,
    displayCreate,
    displayDestroy,
    displayFlushClients,
    displayGetEventLoop,
    eventLoopDispatch,
    listen,
    unlisten,
  )
import Wlroots.XdgShell
  ( Popup,
    Toplevel,
    popupDestroy,
    popupGeometry,
    popupInitialCommit,
    popupNewPopup,
    popupParent,
    popupPosition,
    popupScheduleConfigure,
    popupSurface,
    popupSurfaceOrigin,
    toplevelAppId,
    toplevelDestroy,
    toplevelGeometry,
    toplevelInitialCommit,
    toplevelNewPopup,
    toplevelPopupSurfaceAt,
    toplevelSetAppId,
    toplevelSetSize,
    toplevelSetTitle,
    toplevelSurface,
    toplevelSurfaceAt,
    toplevelTitle,
    xdgShellCreate,
    xdgShellNewToplevel,
  )

-- | The listeners on an object, which have to be removed before the object goes.
type Listeners = IORef [Listener]

-- | Runs the action every time the signal is emitted.
hear :: Listeners -> Ptr (Signal a) -> (Ptr a -> IO ()) -> IO ()
hear listeners signal action = listen signal action >>= \listener -> modifyIORef' listeners (listener :)

-- | A list for the listeners on an object, which is emptied when the signal of its
-- destruction comes.
scope :: Ptr (Signal ()) -> IO Listeners
scope destroyed = do
  listeners <- newIORef []
  hear listeners destroyed $ \_ -> readIORef listeners >>= mapM_ unlisten >> modifyIORef' listeners (const [])
  pure listeners

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  seconds <- maybe 20 read . listToMaybe <$> getArgs :: IO Int
  display <- displayCreate
  _ <- compositorCreate display 6 nullPtr
  _ <- shmCreate display
  _ <- subcompositorCreate display
  _ <- dataDeviceManagerCreate display
  shell <- xdgShellCreate display 6
  seat <- seatCreate display "seat0"
  seatSetCapabilities seat [HasPointer, HasKeyboard]
  keyboard <- keyboardCreate seat
  backend <- headlessBackendCreate display
  _ <- backendStart backend
  _ <- outputCreate backend display 1280 720
  Just socket <- displayAddSocketAuto display
  putStrLn ("socket: " ++ socket)

  listeners <- newIORef []
  focused <- newIORef Nothing
  seatRequestSetCursor seat >>= \signal -> hear listeners signal (cursor seat)
  xdgShellNewToplevel shell >>= \signal -> hear listeners signal (toplevel seat focused)

  loop <- displayGetEventLoop display
  forM_ [1 .. seconds * 20 :: Int] $ \tick -> do
    _ <- eventLoopDispatch loop 50
    -- Once a second, click on the window which has the pointer: some clients open a popup then.
    when (tick `mod` 20 == 0) $ readIORef focused >>= mapM_ (click seat (fromIntegral tick))
    displayFlushClients display

  readIORef listeners >>= mapM_ unlisten
  keyboardDestroy keyboard
  backendDestroy backend
  displayDestroy display

cursor :: Ptr Seat -> Ptr CursorRequest -> IO ()
cursor seat request = do
  allowed <- cursorRequestAllowed seat request
  surface <- cursorRequestSurface request
  hotspot <- cursorRequestHotspot request
  putStrLn ("cursor request: allowed=" ++ show allowed ++ " surface=" ++ maybe "none" (const "yes") surface ++ " hotspot=" ++ show hotspot)

toplevel :: Ptr Seat -> IORef (Maybe (Ptr Surface)) -> Ptr Toplevel -> IO ()
toplevel seat focused window = do
  surface <- toplevelSurface window
  putStrLn "new toplevel"
  listeners <- toplevelDestroy window >>= scope
  toplevelDestroy window >>= \signal -> hear listeners signal (\_ -> writeIORef focused Nothing)
  onSurface <- surfaceDestroy surface >>= scope
  entered <- newIORef False
  toplevelSetAppId window >>= \signal -> hear listeners signal $ \(_ :: Ptr ()) ->
    toplevelAppId window >>= \appId -> putStrLn ("  app id: " ++ show appId)
  toplevelSetTitle window >>= \signal -> hear listeners signal $ \(_ :: Ptr ()) ->
    toplevelTitle window >>= \title -> putStrLn ("  title: " ++ show title)
  watchSubsurfaces onSurface "the window" surface
  toplevelNewPopup window >>= \signal -> hear listeners signal popup
  surfaceCommit surface >>= \signal -> hear onSurface signal $ \(_ :: Ptr ()) -> do
    initial <- toplevelInitialCommit window
    when initial $ toplevelSetSize window 0 0
    unless initial $ do
      geometry <- toplevelGeometry window
      tree <- surfaceTree surface
      putStrLn ("  commit: geometry=" ++ show geometry ++ " tree=" ++ show [(x, y) | (_, x, y) <- tree])
      at <- toplevelSurfaceAt window 10 10
      putStrLn ("  surface at (10,10): " ++ maybe "nothing" (\(found, x, y) -> (if found == surface then "the window" else "a subsurface") ++ " at " ++ show (x, y)) at)
      inPopup <- toplevelPopupSurfaceAt window 10 10
      putStrLn ("  popup surface at (10,10): " ++ maybe "nothing" (const "found") inPopup)
      first <- not <$> readIORef entered
      when first $ do
        writeIORef entered True
        writeIORef focused (Just surface)
        pointerNotifyEnter seat surface 10 10

-- | Tells about the subsurfaces which a surface gets, and which they get.
watchSubsurfaces :: Listeners -> String -> Ptr Surface -> IO ()
watchSubsurfaces listeners name surface =
  surfaceNewSubsurface surface >>= \signal -> hear listeners signal $ \subsurface -> do
    position <- subsurfacePosition subsurface
    putStrLn ("  new subsurface of " ++ name ++ " at " ++ show position)
    child <- subsurfaceSurface subsurface
    owned <- surfaceDestroy child >>= scope
    watchSubsurfaces owned "a subsurface" child

popup :: Ptr Popup -> IO ()
popup new = do
  surface <- popupSurface new
  listeners <- popupDestroy new >>= scope
  onSurface <- surfaceDestroy surface >>= scope
  parent <- popupParent new
  position <- popupPosition new
  putStrLn ("  new popup: parent=" ++ maybe "none" (const "yes") parent ++ " position=" ++ show position)
  watchSubsurfaces onSurface "a popup" surface
  popupNewPopup new >>= \signal -> hear listeners signal popup
  surfaceCommit surface >>= \signal -> hear onSurface signal $ \(_ :: Ptr ()) -> do
    -- A popup is shown only after its first commit has been answered
    initial <- popupInitialCommit new
    when initial (popupScheduleConfigure new)
    geometry <- popupGeometry new
    inWindow <- popupSurfaceOrigin new
    putStrLn ("  popup commit: geometry=" ++ show geometry ++ " in the window: " ++ show inWindow)

-- | Moves the pointer and presses and releases the left button on the surface.
click :: Ptr Seat -> Word32 -> Ptr Surface -> IO ()
click seat time _ = do
  pointerNotifyMotion seat time 60 60
  pointerNotifyFrame seat
  pointerNotifyButton seat time 0x110 True
  pointerNotifyFrame seat
  pointerNotifyButton seat (time + 1) 0x110 False
  pointerNotifyFrame seat
  pointerNotifyButton seat (time + 2) 0x111 True
  pointerNotifyFrame seat
  pointerNotifyButton seat (time + 3) 0x111 False
  pointerNotifyFrame seat
  putStrLn "  (clicked)"
