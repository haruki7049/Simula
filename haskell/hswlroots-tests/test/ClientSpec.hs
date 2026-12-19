{-# LANGUAGE ScopedTypeVariables #-}

-- | The bindings with a real client: a client in a thread of its own (see
-- "TestClient") makes windows, subsurfaces and popups, and the compositor of the
-- test hears of them through the bindings.
module ClientSpec (spec) where

import Control.Monad (unless)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust)
import Data.Word (Word8)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekByteOff)
import Harness
  ( Listeners,
    Rig (rigDisplay, rigKeyboard, rigSeat, rigShell),
    dispatchUntil,
    hear,
    scope,
    withTest,
  )
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)
import TestClient
  ( Client,
    ClientState
      ( stateActivated,
        stateAxisEvents,
        stateAxisValue,
        stateButton,
        stateCloseRequested,
        stateConfigureSize,
        stateFrames,
        stateKey,
        stateKeyboardEntered,
        stateModifiers,
        stateOutputDone,
        stateOutputScale,
        stateOutputSize,
        statePointer,
        statePointerEntered,
        statePointerMotions,
        statePopupsConfigured
      ),
    WindowSpec
      ( windowColor,
        windowGeometry,
        windowOpaque,
        windowScale,
        windowSize,
        windowViewport
      ),
    addSubsurface,
    clientState,
    closeWindow,
    damageWindow,
    defaultWindow,
    dropSubsurface,
    openPopup,
    openWindow,
  )
import Wlroots.Buffer
  ( Box (Box),
    Buffer,
    bufferCopyBgra,
    bufferDestroy,
    bufferSize,
    bufferUnlock,
    surfaceBuffer,
    surfaceDamage,
    surfaceOpaque,
    surfaceTakeKept,
  )
import Wlroots.Compositor
  ( Subsurface,
    Surface,
    subsurfaceDestroy,
    subsurfacePosition,
    subsurfaceSurface,
    surfaceCommit,
    surfaceDestroy,
    surfaceMap,
    surfaceMapped,
    surfaceNewSubsurface,
    surfaceReadRgba,
    surfaceScale,
    surfaceSendFrameDone,
    surfaceSize,
    surfaceTextureSize,
    surfaceTree,
    surfaceUnmap,
  )
import Wlroots.Output
  ( backendDestroy,
    backendStart,
    headlessBackendCreate,
    outputCreate,
    outputScale,
    outputSetScale,
  )
import Wlroots.Seat
  ( cursorRequestAllowed,
    cursorRequestHotspot,
    cursorRequestSurface,
    keyboardClearFocus,
    keyboardEnter,
    keyboardKey,
    pointerClearFocus,
    pointerNotifyAxis,
    pointerNotifyButton,
    pointerNotifyEnter,
    pointerNotifyFrame,
    pointerNotifyMotion,
    seatRequestSetCursor,
  )
import Wlroots.Wayland (listen, unlisten)
import Wlroots.XdgShell
  ( Popup,
    Toplevel,
    popupDestroy,
    popupGeometry,
    popupInitialCommit,
    popupNewPopup,
    popupParent,
    popupPopupSurfaceAt,
    popupPosition,
    popupScheduleConfigure,
    popupSurface,
    popupSurfaceAt,
    popupSurfaceOrigin,
    toplevelAppId,
    toplevelDestroy,
    toplevelGeometry,
    toplevelInitialCommit,
    toplevelNewPopup,
    toplevelPopupSurfaceAt,
    toplevelSendClose,
    toplevelSetActivated,
    toplevelSetAppId,
    toplevelSetSize,
    toplevelSetTitle,
    toplevelSurface,
    toplevelSurfaceAt,
    toplevelTitle,
    xdgShellNewToplevel,
  )

-- What the compositor has seen of a client -------------------------------------

-- | What one commit of the window showed.
data Commit = Commit
  { commitDamage :: Maybe Box,
    commitSize :: Maybe (Int, Int),
    -- | The bytes B, G, R, A of the pixel at the top left corner, and at (15, 15)
    commitCorner :: [Word8],
    commitInside :: [Word8],
    commitOpaque :: Bool,
    commitTextureSize :: Maybe (Int, Int),
    -- | The scale of the buffer, and the size of the surface in its own units
    commitScale :: Int,
    commitSurfaceSize :: (Int, Int)
  }
  deriving (Eq, Show)

-- | What a popup showed at its latest commit.
data PopupSeen = PopupSeen
  { popupPointer :: Ptr Popup,
    popupSurfaceSeen :: Ptr Surface,
    popupParentSeen :: Maybe (Ptr Surface),
    popupPositionSeen :: (Double, Double),
    popupGeometrySeen :: Box,
    popupOrigin :: (Double, Double)
  }

data Seen = Seen
  { seenToplevel :: Maybe (Ptr Toplevel),
    seenSurface :: Maybe (Ptr Surface),
    seenAppId :: Maybe String,
    seenTitle :: Maybe String,
    seenGeometry :: Maybe Box,
    seenInitialCommits :: Int,
    seenCommits :: [Commit],
    seenMapped :: Bool,
    seenUnmapped :: Bool,
    seenSurfaceDestroyed :: Bool,
    seenToplevelDestroyed :: Bool,
    seenSubsurfaces :: [(Ptr Subsurface, (Int, Int), Ptr Surface)],
    seenPopups :: [PopupSeen],
    seenSubsurfacesGone :: Int,
    -- | The buffers which have a listener for their destruction
    seenHooked :: [Ptr Buffer],
    seenBuffersGone :: Int,
    -- | The size of the buffer which was kept for each subsurface when it was heard of
    seenKept :: [Maybe (Int, Int)]
  }

emptySeen :: Seen
emptySeen = Seen Nothing Nothing Nothing Nothing Nothing 0 [] False False False False [] [] 0 [] 0 []

-- | What the compositor has seen of the window, as the commits say.
modifySeen :: IORef Seen -> (Seen -> Seen) -> IO ()
modifySeen = modifyIORef'

-- | Hears the windows of the client. The first commit of a window is answered
-- with a size of 0 by 0, as a compositor has to.
watchToplevels :: Rig -> Listeners -> IORef Seen -> IO ()
watchToplevels rig listeners seen = do
  signal <- xdgShellNewToplevel (rigShell rig)
  hear listeners signal $ \toplevel -> do
    surface <- toplevelSurface toplevel
    onToplevel <- toplevelDestroy toplevel >>= \d -> scope d (modifySeen seen (\s -> s {seenToplevelDestroyed = True}))
    onSurface <- surfaceDestroy surface >>= \d -> scope d (modifySeen seen (\s -> s {seenSurfaceDestroyed = True}))
    modifySeen seen (\s -> s {seenToplevel = Just toplevel, seenSurface = Just surface})
    -- Its commits are heard of from the start, so there is nothing to keep
    surfaceTakeKept surface >>= mapM_ bufferUnlock
    toplevelSetAppId toplevel >>= \s -> hear onToplevel s $ \(_ :: Ptr ()) ->
      toplevelAppId toplevel >>= \a -> modifySeen seen (\x -> x {seenAppId = a})
    toplevelSetTitle toplevel >>= \s -> hear onToplevel s $ \(_ :: Ptr ()) ->
      toplevelTitle toplevel >>= \t -> modifySeen seen (\x -> x {seenTitle = t})
    surfaceMap surface >>= \s -> hear onSurface s $ \(_ :: Ptr ()) -> modifySeen seen (\x -> x {seenMapped = True})
    surfaceUnmap surface >>= \s -> hear onSurface s $ \(_ :: Ptr ()) -> modifySeen seen (\x -> x {seenUnmapped = True})
    surfaceNewSubsurface surface >>= \s -> hear onSurface s $ \subsurface -> do
      position <- subsurfacePosition subsurface
      child <- subsurfaceSurface subsurface
      -- It has committed its buffer before it was heard of
      kept <- surfaceTakeKept child
      size <- mapM bufferSize kept
      mapM_ bufferUnlock kept
      modifySeen seen (\x -> x {seenSubsurfaces = seenSubsurfaces x ++ [(subsurface, position, child)], seenKept = seenKept x ++ [size]})
      _ <- subsurfaceDestroy subsurface >>= \d -> scope d (modifySeen seen (\x -> x {seenSubsurfacesGone = seenSubsurfacesGone x + 1}))
      pure ()
    toplevelNewPopup toplevel >>= \s -> hear onToplevel s (watchPopup seen)
    surfaceCommit surface >>= \s -> hear onSurface s $ \(_ :: Ptr ()) -> do
      initial <- toplevelInitialCommit toplevel
      if initial
        then do
          toplevelSetSize toplevel 0 0
          modifySeen seen (\x -> x {seenInitialCommits = seenInitialCommits x + 1})
        else do
          geometry <- toplevelGeometry toplevel
          commit <- observeCommit surface
          modifySeen seen (\x -> x {seenGeometry = Just geometry, seenCommits = seenCommits x ++ [commit]})
          hookBuffer seen surface

-- | Counts the buffers of the surface which are destroyed. The listener is removed when
-- the buffer goes, which is when the signal comes.
hookBuffer :: IORef Seen -> Ptr Surface -> IO ()
hookBuffer seen surface = surfaceBuffer surface >>= mapM_ hook
  where
    hook buffer = do
      known <- seenHooked <$> readIORef seen
      unless (buffer `elem` known) $ do
        modifySeen seen (\x -> x {seenHooked = buffer : seenHooked x})
        signal <- bufferDestroy buffer
        self <- newIORef Nothing
        listener <- listen signal $ \(_ :: Ptr ()) -> do
          modifySeen seen (\x -> x {seenBuffersGone = seenBuffersGone x + 1})
          readIORef self >>= mapM_ unlisten
        writeIORef self (Just listener)

-- | Hears a popup, and the popups of that.
watchPopup :: IORef Seen -> Ptr Popup -> IO ()
watchPopup seen popup = do
  surface <- popupSurface popup
  onPopup <- popupDestroy popup >>= \d -> scope d (pure ())
  onSurface <- surfaceDestroy surface >>= \d -> scope d (pure ())
  popupNewPopup popup >>= \s -> hear onPopup s (watchPopup seen)
  surfaceCommit surface >>= \s -> hear onSurface s $ \(_ :: Ptr ()) -> do
    initial <- popupInitialCommit popup
    -- A popup is shown only after its first commit has been answered
    if initial
      then popupScheduleConfigure popup
      else do
        parent <- popupParent popup
        position <- popupPosition popup
        geometry <- popupGeometry popup
        origin <- popupSurfaceOrigin popup
        let entry = PopupSeen popup surface parent position geometry origin
        modifySeen seen $ \x -> x {seenPopups = [if popupPointer p == popup then entry else p | p <- seenPopups x] ++ [entry | not (any ((== popup) . popupPointer) (seenPopups x))]}

-- | What the latest commit of the surface shows. The buffer is valid only now.
observeCommit :: Ptr Surface -> IO Commit
observeCommit surface = do
  damage <- surfaceDamage surface
  opaque <- surfaceOpaque surface
  texture <- surfaceTextureSize surface
  scale <- surfaceScale surface
  extent <- surfaceSize surface
  current <- surfaceBuffer surface
  case current of
    Nothing -> pure (Commit damage Nothing [] [] opaque texture scale extent)
    Just buffer -> do
      size@(width, height) <- bufferSize buffer
      allocaBytes (width * height * 4) $ \destination -> do
        copied <- bufferCopyBgra buffer destination (width * 4) (Box 0 0 width height)
        let pixel x y = mapM (\i -> peekByteOff destination ((y * width + x) * 4 + i)) [0 .. 3]
        corner <- if copied then pixel 0 0 else pure []
        inside <- if copied && width > 15 && height > 15 then pixel 15 15 else pure []
        pure (Commit damage (Just size) corner inside opaque texture scale extent)

-- | Waits until the window is shown, and has had a commit.
mapped :: Rig -> IORef Seen -> IO ()
mapped rig seen = do
  ok <- dispatchUntil rig (not . null . seenCommits <$> readIORef seen)
  ok `shouldBe` True

-- | The first commit of the window which is not the initial one.
firstCommit :: IORef Seen -> IO Commit
firstCommit seen =
  readIORef seen >>= \s -> case seenCommits s of
    commit : _ -> pure commit
    [] -> fail "the window has not been committed"

-- | The commit after that.
secondCommit :: IORef Seen -> IO Commit
secondCommit seen =
  readIORef seen >>= \s -> case drop 1 (seenCommits s) of
    commit : _ -> pure commit
    [] -> fail "the window has not been committed twice"

-- | Opens the default window, and waits until it is shown.
withWindow :: (Rig -> Listeners -> Ptr Client -> IORef Seen -> IO ()) -> IO ()
withWindow body = withTest False $ \rig listeners client -> do
  seen <- newIORef emptySeen
  watchToplevels rig listeners seen
  openWindow client defaultWindow
  mapped rig seen
  body rig listeners client seen

-- | The toplevel and the surface of the window.
window :: IORef Seen -> IO (Ptr Toplevel, Ptr Surface)
window seen = do
  s <- readIORef seen
  case (seenToplevel s, seenSurface s) of
    (Just toplevel, Just surface) -> pure (toplevel, surface)
    _ -> fail "there is no window"

-- Colors, as the bytes B, G, R, A of a pixel
bytesOf :: Int -> [Word8]
bytesOf color = [fromIntegral (color `mod` 256), fromIntegral ((color `div` 256) `mod` 256), fromIntegral ((color `div` 65536) `mod` 256), fromIntegral ((color `div` 16777216) `mod` 256)]

spec :: Spec
spec = do
  specWindow
  specSurfaces
  specSeat
  specOutput
  specRenderer

-- Windows ---------------------------------------------------------------------

specWindow :: Spec
specWindow = describe "a window of a client" $ do
  it "tells its app id, its title and its geometry, and answers the first commit once" $
    withWindow $ \_ _ _ seen -> do
      s <- readIORef seen
      seenAppId s `shouldBe` Just "org.example.app"
      seenTitle s `shouldBe` Just "Example"
      seenGeometry s `shouldBe` Just (Box 10 20 150 60)
      seenInitialCommits s `shouldBe` 1
      seenMapped s `shouldBe` True

  it "shows the buffer of the client, the size and the pixels of which can be read" $
    withWindow $ \_ _ _ seen -> do
      commit <- firstCommit seen
      commitSize commit `shouldBe` Just (200, 100)
      commitCorner commit `shouldBe` bytesOf 0xff112233
      commitInside commit `shouldBe` bytesOf 0xff112233
      -- Without a renderer, the buffer is not a texture
      commitTextureSize commit `shouldBe` Nothing

  it "is as large in units as its buffer has pixels, when the buffer has a scale of 1" $
    withWindow $ \_ _ _ seen -> do
      commit <- firstCommit seen
      commitScale commit `shouldBe` 1
      commitSurfaceSize commit `shouldBe` (200, 100)

  it "has a surface which is smaller than its buffer by the scale of the buffer" $
    withTest False $ \rig listeners client -> do
      seen <- newIORef emptySeen
      watchToplevels rig listeners seen
      -- A buffer of 400 by 200 pixels at a scale of 2 is a window of 200 by 100 units
      openWindow client defaultWindow {windowSize = (400, 200), windowGeometry = (0, 0, 200, 100), windowScale = 2}
      mapped rig seen
      commit <- firstCommit seen
      -- The pixels of the buffer are what the client drew; the scale only says how many make a unit
      commitSize commit `shouldBe` Just (400, 200)
      commitScale commit `shouldBe` 2
      commitSurfaceSize commit `shouldBe` (200, 100)
      commitCorner commit `shouldBe` bytesOf 0xff112233

  it "has a surface of the size which wp_viewport gives, whatever its buffer is" $
    withTest False $ \rig listeners client -> do
      seen <- newIORef emptySeen
      watchToplevels rig listeners seen
      -- The buffer is 400 by 200 pixels at a scale of 1, which is 400 by 200 units, but the client
      -- says that the window is 200 by 100 units: it draws four times the pixels, as a GL surface does
      openWindow client defaultWindow {windowSize = (400, 200), windowGeometry = (0, 0, 200, 100), windowViewport = Just (200, 100)}
      mapped rig seen
      commit <- firstCommit seen
      commitSize commit `shouldBe` Just (400, 200)
      commitScale commit `shouldBe` 1
      commitSurfaceSize commit `shouldBe` (200, 100)

  it "tells the damage of a window with a scale in pixels of the buffer" $
    withTest False $ \rig listeners client -> do
      seen <- newIORef emptySeen
      watchToplevels rig listeners seen
      openWindow client defaultWindow {windowSize = (400, 200), windowGeometry = (0, 0, 200, 100), windowScale = 2}
      mapped rig seen
      damageWindow client (40, 60, 100, 80) 0xff102030 0xff405060
      ok <- dispatchUntil rig ((>= 2) . length . seenCommits <$> readIORef seen)
      ok `shouldBe` True
      commit <- secondCommit seen
      commitDamage commit `shouldBe` Just (Box 40 60 100 80)
      commitScale commit `shouldBe` 2

  it "reads the pixels of a format without alpha as opaque" $
    withTest False $ \rig listeners client -> do
      seen <- newIORef emptySeen
      watchToplevels rig listeners seen
      openWindow client defaultWindow {windowOpaque = True, windowColor = 0x00112233}
      mapped rig seen
      commit <- firstCommit seen
      -- The unused byte comes out as 0xff
      commitCorner commit `shouldBe` bytesOf 0xff112233

  it "tells the damage of a commit, and shows the new pixels" $
    withWindow $ \rig _ client seen -> do
      damageWindow client (10, 10, 20, 20) 0xff102030 0xff405060
      ok <- dispatchUntil rig ((>= 2) . length . seenCommits <$> readIORef seen)
      ok `shouldBe` True
      commit <- secondCommit seen
      commitDamage commit `shouldBe` Just (Box 10 10 20 20)
      commitCorner commit `shouldBe` bytesOf 0xff102030
      commitInside commit `shouldBe` bytesOf 0xff405060

  it "tells when a buffer which a commit has replaced is destroyed" $
    withWindow $ \rig _ client seen -> do
      seenBuffersGone <$> readIORef seen `shouldReturn` 0
      damageWindow client (10, 10, 20, 20) 0xff102030 0xff405060
      ok <- dispatchUntil rig ((>= 1) . seenBuffersGone <$> readIORef seen)
      ok `shouldBe` True

  it "gets the size which the compositor asks for, and whether it has the focus" $
    withWindow $ \rig _ client seen -> do
      (toplevel, _) <- window seen
      toplevelSetSize toplevel 320 240
      sized <- dispatchUntil rig ((== (320, 240)) . stateConfigureSize <$> clientState client)
      sized `shouldBe` True
      toplevelSetActivated toplevel True
      active <- dispatchUntil rig (stateActivated <$> clientState client)
      active `shouldBe` True
      toplevelSetActivated toplevel False
      inactive <- dispatchUntil rig (not . stateActivated <$> clientState client)
      inactive `shouldBe` True

  it "is closed when the compositor asks the client to, and tells that it is gone" $
    withWindow $ \rig _ client seen -> do
      (toplevel, _) <- window seen
      toplevelSendClose toplevel
      closed <- dispatchUntil rig (stateCloseRequested <$> clientState client)
      closed `shouldBe` True
      gone <- dispatchUntil rig (seenToplevelDestroyed <$> readIORef seen)
      gone `shouldBe` True
      s <- readIORef seen
      seenUnmapped s `shouldBe` True
      seenSurfaceDestroyed s `shouldBe` True

  it "is unmapped and destroyed when the client destroys it" $
    withWindow $ \rig _ client seen -> do
      closeWindow client
      gone <- dispatchUntil rig (seenToplevelDestroyed <$> readIORef seen)
      gone `shouldBe` True
      s <- readIORef seen
      seenUnmapped s `shouldBe` True
      seenSurfaceDestroyed s `shouldBe` True

  it "lets the client draw the next frame when the compositor says so" $
    withWindow $ \rig _ client seen -> do
      (_, surface) <- window seen
      surfaceMapped surface `shouldReturn` True
      stateFrames <$> clientState client `shouldReturn` 0
      surfaceSendFrameDone surface
      ok <- dispatchUntil rig ((== 1) . stateFrames <$> clientState client)
      ok `shouldBe` True

-- Subsurfaces and popups -----------------------------------------------------------

specSurfaces :: Spec
specSurfaces = describe "the surfaces of a window" $ do
  it "has a subsurface which is placed relative to its parent" $
    withWindow $ \rig _ client seen -> do
      (_, surface) <- window seen
      addSubsurface client (30, 40) (50, 20) 0xff00ff00
      ok <- dispatchUntil rig ((== 1) . length . seenSubsurfaces <$> readIORef seen)
      ok `shouldBe` True
      [(subsurface, position, child)] <- seenSubsurfaces <$> readIORef seen
      position `shouldBe` (30, 40)
      subsurfaceSurface subsurface `shouldReturn` child
      -- Once the subsurface is mapped, the tree has both, from the root to the leaves
      _ <- dispatchUntil rig ((== 2) . length <$> surfaceTree surface)
      tree <- surfaceTree surface
      tree `shouldBe` [(surface, 0, 0), (child, 30, 40)]

  it "keeps the buffer which a subsurface committed before it was heard of" $
    withWindow $ \rig _ client seen -> do
      _ <- window seen
      addSubsurface client (30, 40) (50, 20) 0xff00ff00
      ok <- dispatchUntil rig ((== 1) . length . seenSubsurfaces <$> readIORef seen)
      ok `shouldBe` True
      kept <- seenKept <$> readIORef seen
      kept `shouldBe` [Just (50, 20)]

  it "tells when a subsurface is destroyed, and leaves the tree with the window only" $
    withWindow $ \rig _ client seen -> do
      (_, surface) <- window seen
      addSubsurface client (30, 40) (50, 20) 0xff00ff00
      _ <- dispatchUntil rig ((== 2) . length <$> surfaceTree surface)
      dropSubsurface client
      ok <- dispatchUntil rig ((== 1) . seenSubsurfacesGone <$> readIORef seen)
      ok `shouldBe` True
      tree <- surfaceTree surface
      map (\(found, _, _) -> found) tree `shouldBe` [surface]

  it "finds the surface at a position, whichever of the window and its subsurfaces it is" $
    withWindow $ \rig _ client seen -> do
      (toplevel, surface) <- window seen
      addSubsurface client (30, 40) (50, 20) 0xff00ff00
      _ <- dispatchUntil rig ((== 1) . length . seenSubsurfaces <$> readIORef seen)
      [(_, _, child)] <- seenSubsurfaces <$> readIORef seen
      _ <- dispatchUntil rig ((== 2) . length <$> surfaceTree surface)
      toplevelSurfaceAt toplevel 35 45 `shouldReturn` Just (child, 5, 5)
      toplevelSurfaceAt toplevel 5 5 `shouldReturn` Just (surface, 5, 5)
      -- Inside the buffer of the window, but outside the subsurface
      toplevelSurfaceAt toplevel 150 90 `shouldReturn` Just (surface, 150, 90)
      -- Outside everything
      toplevelSurfaceAt toplevel 250 10 `shouldReturn` Nothing

  it "has a popup, which is placed relative to the geometry of its parent" $
    withWindow $ \rig _ client seen -> do
      (toplevel, surface) <- window seen
      -- 60 by 30, centered on the anchor (20, 10, 100, 40), and 5 and 7 further
      openPopup client (20, 10, 100, 40) (60, 30) (5, 7) 0xff0000ff False
      ok <- dispatchUntil rig ((== 1) . length . filter ((/= Box 0 0 0 0) . popupGeometrySeen) . seenPopups <$> readIORef seen)
      ok `shouldBe` True
      [popup] <- seenPopups <$> readIORef seen
      popupParentSeen popup `shouldBe` Just surface
      popupGeometrySeen popup `shouldBe` Box 0 0 60 30
      -- In the surface of the parent: (20 + 50 - 30 + 5, 10 + 20 - 15 + 7) of the
      -- geometry, which starts at (10, 20)
      popupPositionSeen popup `shouldBe` (55, 42)
      popupOrigin popup `shouldBe` (55, 42)
      -- Which one of the surfaces is at a position
      toplevelPopupSurfaceAt toplevel 60 50 `shouldReturn` Just (popupSurfaceSeen popup, 5, 8)
      toplevelPopupSurfaceAt toplevel 5 5 `shouldReturn` Nothing
      popupSurfaceAt (popupPointer popup) 5 8 `shouldReturn` Just (popupSurfaceSeen popup, 5, 8)
      popupPopupSurfaceAt (popupPointer popup) 5 8 `shouldReturn` Nothing

  it "has a popup of a popup, placed in the surface of the popup" $
    withWindow $ \rig _ client seen -> do
      openPopup client (20, 10, 100, 40) (60, 30) (5, 7) 0xff0000ff False
      _ <- dispatchUntil rig ((== 1) . stateCountPopups <$> clientState client)
      -- Centered on the anchor (0, 0, 60, 30) of the first popup
      openPopup client (0, 0, 60, 30) (20, 10) (0, 0) 0xff00ffff True
      ok <- dispatchUntil rig ((== 2) . length . filter ((/= Box 0 0 0 0) . popupGeometrySeen) . seenPopups <$> readIORef seen)
      ok `shouldBe` True
      [first, second] <- seenPopups <$> readIORef seen
      popupParentSeen second `shouldBe` Just (popupSurfaceSeen first)
      popupPositionSeen second `shouldBe` (20, 10)
      -- In the surface of the window, through the first popup
      popupOrigin second `shouldBe` (75, 52)
  where
    stateCountPopups = statePopupsConfigured

-- The seat ---------------------------------------------------------------------

-- Outputs ---------------------------------------------------------------------

specOutput :: Spec
specOutput = describe "an output with a client" $
  it "tells the client its scale, and leaves its size in pixels alone" $
    withTest False $ \rig _ client -> do
      backend <- headlessBackendCreate (rigDisplay rig)
      _ <- backendStart backend
      Just output <- outputCreate backend (rigDisplay rig) 1920 1080
      -- The client is already there: the output is announced to it as it appears
      told <- dispatchUntil rig ((>= 1) . stateOutputDone <$> clientState client)
      told `shouldBe` True
      before <- clientState client
      stateOutputScale before `shouldBe` 1
      stateOutputSize before `shouldBe` (1920, 1080)
      outputScale output `shouldReturn` 1
      outputSetScale output 2 `shouldReturn` True
      outputScale output `shouldReturn` 2
      scaled <- dispatchUntil rig ((== 2) . stateOutputScale <$> clientState client)
      scaled `shouldBe` True
      after <- clientState client
      stateOutputSize after `shouldBe` (1920, 1080)
      -- And back
      outputSetScale output 1 `shouldReturn` True
      back <- dispatchUntil rig ((== 1) . stateOutputScale <$> clientState client)
      back `shouldBe` True
      backendDestroy backend

specSeat :: Spec
specSeat = describe "the seat" $ do
  it "gives the pointer to a surface, and moves, presses and scrolls it" $
    withWindow $ \rig _ client seen -> do
      (_, surface) <- window seen
      pointerNotifyEnter (rigSeat rig) surface 12.5 7.25
      pointerNotifyFrame (rigSeat rig)
      entered <- dispatchUntil rig (statePointerEntered <$> clientState client)
      entered `shouldBe` True
      statePointer <$> clientState client `shouldReturn` (12.5, 7.25)
      pointerNotifyMotion (rigSeat rig) 10 40 30
      pointerNotifyFrame (rigSeat rig)
      moved <- dispatchUntil rig ((== 1) . statePointerMotions <$> clientState client)
      moved `shouldBe` True
      statePointer <$> clientState client `shouldReturn` (40, 30)
      -- BTN_LEFT
      pointerNotifyButton (rigSeat rig) 20 0x110 True
      pointerNotifyFrame (rigSeat rig)
      pressed <- dispatchUntil rig ((== (0x110, True)) . stateButton <$> clientState client)
      pressed `shouldBe` True
      pointerNotifyButton (rigSeat rig) 30 0x110 False
      pointerNotifyFrame (rigSeat rig)
      released <- dispatchUntil rig ((== (0x110, False)) . stateButton <$> clientState client)
      released `shouldBe` True
      -- One step down of a wheel
      pointerNotifyAxis (rigSeat rig) 40 True 15 1
      pointerNotifyFrame (rigSeat rig)
      scrolled <- dispatchUntil rig ((>= 1) . stateAxisEvents <$> clientState client)
      scrolled `shouldBe` True
      stateAxisValue <$> clientState client `shouldReturn` 15
      pointerClearFocus (rigSeat rig)
      left <- dispatchUntil rig (not . statePointerEntered <$> clientState client)
      left `shouldBe` True

  it "hears the cursor which the client with the pointer asks for, and trusts it" $
    withWindow $ \rig listeners _ seen -> do
      (_, surface) <- window seen
      requests <- newIORef []
      seatRequestSetCursor (rigSeat rig) >>= \signal -> hear listeners signal $ \request -> do
        allowed <- cursorRequestAllowed (rigSeat rig) request
        cursorSurface <- cursorRequestSurface request
        hotspot <- cursorRequestHotspot request
        modifyIORef' requests (++ [(allowed, isJust cursorSurface, hotspot)])
      pointerNotifyEnter (rigSeat rig) surface 5 5
      pointerNotifyFrame (rigSeat rig)
      -- The client asks for a cursor as soon as the pointer enters
      ok <- dispatchUntil rig (not . null <$> readIORef requests)
      ok `shouldBe` True
      readIORef requests `shouldReturn` [(True, True, (3, 4))]

  it "gives the keyboard to a surface, and presses and releases keys" $
    withWindow $ \rig _ client seen -> do
      (_, surface) <- window seen
      keyboardEnter (rigKeyboard rig) surface
      entered <- dispatchUntil rig (stateKeyboardEntered <$> clientState client)
      entered `shouldBe` True
      -- KEY_A
      keyboardKey (rigKeyboard rig) 10 30 True
      pressed <- dispatchUntil rig ((== (30, True)) . stateKey <$> clientState client)
      pressed `shouldBe` True
      keyboardKey (rigKeyboard rig) 20 30 False
      released <- dispatchUntil rig ((== (30, False)) . stateKey <$> clientState client)
      released `shouldBe` True
      keyboardClearFocus (rigSeat rig)
      left <- dispatchUntil rig (not . stateKeyboardEntered <$> clientState client)
      left `shouldBe` True

  -- The modifiers which the keyboard holds are told to a window when it gets the keyboard.
  -- A key whose release is not given to the keyboard stays held for the next window.
  it "tells a window which gets the keyboard that a key is still held, if its release was not given" $
    withWindow $ \rig _ client seen -> do
      (_, surface) <- window seen
      holdControlWithoutFocus rig client surface
      -- No release
      modifiersAfterEnter rig client surface `shouldReturn` controlMask

  it "lets a key go which is released while no window has the keyboard" $
    withWindow $ \rig _ client seen -> do
      (_, surface) <- window seen
      holdControlWithoutFocus rig client surface
      -- Nobody has the keyboard, and the key goes up all the same
      keyboardKey (rigKeyboard rig) 20 29 False
      modifiersAfterEnter rig client surface `shouldReturn` 0

-- | Control (KEY_LEFTCTRL) goes down while the surface has the keyboard, and then the
-- surface loses it.
holdControlWithoutFocus :: Rig -> Ptr Client -> Ptr Surface -> IO ()
holdControlWithoutFocus rig client surface = do
  keyboardEnter (rigKeyboard rig) surface
  entered <- dispatchUntil rig (stateKeyboardEntered <$> clientState client)
  entered `shouldBe` True
  keyboardKey (rigKeyboard rig) 10 29 True
  held <- dispatchUntil rig ((== controlMask) . stateModifiers <$> clientState client)
  held `shouldBe` True
  keyboardClearFocus (rigSeat rig)
  left <- dispatchUntil rig (not . stateKeyboardEntered <$> clientState client)
  left `shouldBe` True

-- | The modifiers which the client has heard of after the surface gets the keyboard again.
-- A key (KEY_A) is pressed after it, so that the client has handled all that came before.
modifiersAfterEnter :: Rig -> Ptr Client -> Ptr Surface -> IO Int
modifiersAfterEnter rig client surface = do
  keyboardEnter (rigKeyboard rig) surface
  keyboardKey (rigKeyboard rig) 30 30 True
  heard <- dispatchUntil rig ((== (30, True)) . stateKey <$> clientState client)
  heard `shouldBe` True
  stateModifiers <$> clientState client

-- | The bit of Control in the modifiers of xkb
controlMask :: Int
controlMask = 4

-- The renderer -----------------------------------------------------------------

specRenderer :: Spec
specRenderer = describe "a compositor with a renderer" $ do
  it "makes a texture of the buffer, with the size and the pixels of it" $
    withTest True $ \rig listeners client -> do
      seen <- newIORef emptySeen
      watchToplevels rig listeners seen
      openWindow client defaultWindow
      mapped rig seen
      commit <- firstCommit seen
      commitTextureSize commit `shouldBe` Just (200, 100)

  it "reads the pixels of the texture as the bytes R, G, B, A" $
    withTest True $ \rig listeners client -> do
      seen <- newIORef emptySeen
      watchToplevels rig listeners seen
      openWindow client defaultWindow
      mapped rig seen
      (_, surface) <- window seen
      allocaBytes (200 * 100 * 4) $ \destination -> do
        surfaceReadRgba surface destination (200 * 4) `shouldReturn` True
        pixel <- mapM (peekByteOff destination) [0 .. 3] :: IO [Word8]
        -- The color is 0xff112233: red 0x11, green 0x22, blue 0x33
        pixel `shouldBe` [0x11, 0x22, 0x33, 0xff]

  it "knows which surfaces are opaque" $
    withTest True $ \rig listeners client -> do
      seen <- newIORef emptySeen
      watchToplevels rig listeners seen
      openWindow client defaultWindow {windowOpaque = True}
      mapped rig seen
      commit <- firstCommit seen
      -- A format without alpha hides what is behind it
      commitOpaque commit `shouldBe` True

  it "does not take a window with alpha for an opaque one" $
    withTest True $ \rig listeners client -> do
      seen <- newIORef emptySeen
      watchToplevels rig listeners seen
      openWindow client defaultWindow
      mapped rig seen
      commit <- firstCommit seen
      commitOpaque commit `shouldBe` False
