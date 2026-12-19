-- | A compositor for the tests which have a client, and the means to wait for it.
module Harness
  ( withRuntimeDir,
    Rig (..),
    withRig,
    withTest,
    Listeners,
    hear,
    scope,
    dispatchUntil,
  )
where

import Control.Exception (bracket)
import Control.Monad (replicateM_, unless, void)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Foreign.Ptr (Ptr, nullPtr)
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (setEnv)
import System.FilePath ((</>))
import System.Posix.Process (getProcessID)
import TestClient (Client, startClient, stopClient)
import Wlroots.Buffer (shmCreate)
import Wlroots.Compositor (compositorCreate, compositorKeepBuffers, dataDeviceManagerCreate, subcompositorCreate, viewporterCreate)
import Wlroots.Render (pixmanRendererCreate, rendererDestroy, rendererInitWlDisplay)
import Wlroots.Seat (Capability (..), Keyboard, Seat, keyboardCreate, keyboardDestroy, seatCreate, seatSetCapabilities)
import Wlroots.Wayland
  ( Display,
    EventLoop,
    Listener,
    Signal,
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
import Wlroots.XdgShell (XdgShell, xdgShellCreate)

-- | The sockets of the display are made in @XDG_RUNTIME_DIR@.
withRuntimeDir :: IO a -> IO a
withRuntimeDir action = do
  temporary <- getTemporaryDirectory
  pid <- getProcessID
  let directory = temporary </> ("hswlroots-test-" ++ show pid)
  bracket
    (createDirectoryIfMissing True directory >> setEnv "XDG_RUNTIME_DIR" directory)
    (\_ -> removeDirectoryRecursive directory)
    (const action)

-- | The parts of a compositor which the tests use.
data Rig = Rig
  { rigDisplay :: Ptr Display,
    rigLoop :: Ptr EventLoop,
    rigSeat :: Ptr Seat,
    rigKeyboard :: Ptr Keyboard,
    rigShell :: Ptr XdgShell,
    rigSocket :: String
  }

-- | A compositor with a window manager protocol, a seat with a pointer and a
-- keyboard, and a socket. With a renderer, the buffers of the clients are made
-- textures, which can be read; without one, they stay as they are.
withRig :: Bool -> (Rig -> IO a) -> IO a
withRig withRenderer = bracket setup teardown . (\body (rig, _) -> body rig)
  where
    setup = do
      display <- displayCreate
      renderer <-
        if withRenderer
          then do
            made <- pixmanRendererCreate
            _ <- rendererInitWlDisplay made display
            pure made
          else pure nullPtr
      compositor <- compositorCreate display 6 renderer
      -- As the compositor of Simula does, which has no renderer
      unless withRenderer (void (compositorKeepBuffers compositor))
      unless withRenderer (void (shmCreate display))
      _ <- subcompositorCreate display
      _ <- viewporterCreate display
      _ <- dataDeviceManagerCreate display
      shell <- xdgShellCreate display 6
      seat <- seatCreate display "seat0"
      seatSetCapabilities seat [HasPointer, HasKeyboard]
      keyboard <- keyboardCreate seat
      Just socket <- displayAddSocketAuto display
      loop <- displayGetEventLoop display
      pure (Rig display loop seat keyboard shell socket, renderer)
    teardown (rig, renderer) = do
      keyboardDestroy (rigKeyboard rig)
      displayDestroyClients (rigDisplay rig)
      displayDestroy (rigDisplay rig)
      if renderer == nullPtr then pure () else rendererDestroy renderer

-- | The listeners which are to be removed before the object they are on goes.
type Listeners = IORef [Listener]

-- | Runs the action every time the signal is emitted.
hear :: Listeners -> Ptr (Signal a) -> (Ptr a -> IO ()) -> IO ()
hear listeners signal action = listen signal action >>= \listener -> modifyIORef' listeners (listener :)

-- | A list for the listeners on an object, which is emptied when the signal of
-- its destruction comes, after the action has run. wlroots does not like a listener
-- on an object which is gone, and removing it then would write into freed memory.
-- Whatever is to be told of the destruction goes into the action: a listener of
-- the signal of the destruction itself would be removed before it ran.
scope :: Ptr (Signal ()) -> IO () -> IO Listeners
scope destroyed whenGone = do
  listeners <- newIORef []
  hear listeners destroyed $ \_ -> do
    whenGone
    readIORef listeners >>= mapM_ unlisten
    modifyIORef' listeners (const [])
  pure listeners

-- | Dispatches the compositor until the condition holds, for up to five seconds.
-- Returns whether it holds.
dispatchUntil :: Rig -> IO Bool -> IO Bool
dispatchUntil rig condition = go (500 :: Int)
  where
    go 0 = condition
    go n = do
      done <- condition
      if done
        then pure True
        else do
          _ <- eventLoopDispatch (rigLoop rig) 10
          displayFlushClients (rigDisplay rig)
          go (n - 1)

-- | Runs the test with a compositor, a list of listeners on the objects which
-- last as long as the compositor, and a client. The client goes before the
-- compositor does.
withTest :: Bool -> (Rig -> Listeners -> Ptr Client -> IO a) -> IO a
withTest withRenderer body = withRuntimeDir $ withRig withRenderer $ \rig -> do
  listeners <- newIORef []
  bracket
    (startClient (rigSocket rig))
    ( \client -> do
        readIORef listeners >>= mapM_ unlisten
        stopClient client
        -- The compositor hears that the client is gone
        replicateM_ 5 (eventLoopDispatch (rigLoop rig) 5)
    )
    (body rig listeners)
