module CompositorSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Foreign.Ptr (nullPtr)
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (setEnv)
import System.FilePath ((</>))
import System.Posix.Files (getFileStatus, specialDeviceID)
import System.Posix.Process (getProcessID)
import Test.Hspec
  ( Spec,
    describe,
    it,
    pendingWith,
    shouldNotBe,
    shouldReturn,
    shouldSatisfy,
  )
import Wlroots.Buffer (linuxDmabufCreate, shmCreate)
import Wlroots.Compositor
  ( compositorCreate,
    dataDeviceManagerCreate,
    subcompositorCreate,
  )
import Wlroots.Output
  ( backendDestroy,
    backendStart,
    headlessBackendCreate,
    outputCreate,
    outputResize,
  )
import Wlroots.Render
  ( pixmanRendererCreate,
    rendererDestroy,
    rendererInitWlDisplay,
  )
import Wlroots.Seat
  ( Capability (HasKeyboard, HasPointer),
    keyboardCreate,
    keyboardDestroy,
    keyboardKey,
    seatCreate,
    seatRequestSetCursor,
    seatSetCapabilities,
  )
import Wlroots.Wayland
  ( displayAddSocketAuto,
    displayCreate,
    displayDestroy,
    displayFlushClients,
    displayGetEventLoop,
    eventLoopDispatch,
  )
import Wlroots.XdgShell (xdgShellCreate, xdgShellNewToplevel)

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

spec :: Spec
spec = do
  specWithOutputs
  specWithoutRenderer
  specOutput

specWithOutputs :: Spec
specWithOutputs = describe "a compositor without outputs" $
  it "starts, listens, dispatches and stops" $
    withRuntimeDir $ do
      display <- displayCreate
      display `shouldNotBe` nullPtr
      renderer <- pixmanRendererCreate
      renderer `shouldNotBe` nullPtr
      rendererInitWlDisplay renderer display `shouldReturn` True
      compositorCreate display 6 renderer >>= (`shouldNotBe` nullPtr)
      subcompositorCreate display >>= (`shouldNotBe` nullPtr)
      dataDeviceManagerCreate display >>= (`shouldNotBe` nullPtr)
      shell <- xdgShellCreate display 6
      shell `shouldNotBe` nullPtr
      _ <- xdgShellNewToplevel shell
      seat <- seatCreate display "seat0"
      seatRequestSetCursor seat >>= (`shouldNotBe` nullPtr)
      seatSetCapabilities seat [HasPointer, HasKeyboard]
      keyboard <- keyboardCreate seat
      keyboard `shouldNotBe` nullPtr
      -- KEY_A, pressed and released
      keyboardKey keyboard 0 30 True
      keyboardKey keyboard 1 30 False
      socket <- displayAddSocketAuto display
      socket `shouldSatisfy` maybe False (not . null)
      loop <- displayGetEventLoop display
      eventLoopDispatch loop 0 `shouldReturn` 0
      displayFlushClients display
      keyboardDestroy keyboard
      displayDestroy display
      rendererDestroy renderer

-- | The render node of the first GPU, which the DMA-BUF protocol names as the
-- device to allocate on.
renderNode :: FilePath
renderNode = "/dev/dri/renderD128"

specWithoutRenderer :: Spec
specWithoutRenderer = describe "a compositor without a renderer" $ do
  it "starts with the buffers of shared memory" $ withRuntimeDir $ do
    display <- displayCreate
    compositorCreate display 6 nullPtr >>= (`shouldNotBe` nullPtr)
    shmCreate display >>= (`shouldNotBe` nullPtr)
    displayAddSocketAuto display >>= (`shouldSatisfy` maybe False (not . null))
    loop <- displayGetEventLoop display
    eventLoopDispatch loop 0 `shouldReturn` 0
    displayDestroy display

  it "offers DMA-BUFs on the device of the GPU" $ withRuntimeDir $ do
    present <- doesFileExist renderNode
    if not present
      then pendingWith "there is no render node"
      else do
        device <- fromIntegral . specialDeviceID <$> getFileStatus renderNode
        display <- displayCreate
        compositorCreate display 6 nullPtr >>= (`shouldNotBe` nullPtr)
        linuxDmabufCreate display device >>= (`shouldNotBe` nullPtr)
        displayDestroy display

specOutput :: Spec
specOutput = describe "an output" $
  it "is made, and has its size changed, without a renderer" $
    withRuntimeDir $ do
      display <- displayCreate
      backend <- headlessBackendCreate display
      backend `shouldNotBe` nullPtr
      backendStart backend `shouldReturn` True
      made <- outputCreate backend display 1280 720
      made `shouldSatisfy` (/= Nothing)
      forM_ made $ \output -> do
        outputResize output 1920 1080 `shouldReturn` True
        outputResize output 800 600 `shouldReturn` True
      displayAddSocketAuto display >>= (`shouldSatisfy` maybe False (not . null))
      loop <- displayGetEventLoop display
      eventLoopDispatch loop 0 `shouldReturn` 0
      backendDestroy backend
      displayDestroy display
