-- | What a window shows: the images of the buffers its client commits, made from the pixels which
-- the client wrote or from its DMA-BUFs, the fences which tell when the GPU of the client is
-- done, and what is let go of when a window goes. What is decided of it is in "Simula.Wayland.Present".
module Simula.Wayland.Presenting
  ( dropView,
    releaseBuffer,
    upload,
    surfaceUnitsOf,
  )
where

import Control.Monad
  ( forM_,
    join,
    when,
  )
import Data.Either (isRight)
import Data.List
  ( partition,
  )
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Word
  ( Word8,
  )
import Foreign.Ptr
  ( Ptr,
  )
import GHC.Clock (getMonotonicTimeNSec)
import Godot.ClassTypes
  ( Texture2DRD,
    asObject,
  )
import Godot.Classes.P (planeMeshSetSize)
import Godot.Classes.S
  ( shaderMaterialSetShaderParameter,
  )
import Godot.Classes.T (newTexture2DRD, texture2DRDSetTextureRdRid)
import Godot.Core
  ( GodotM,
    MonadIO (..),
    RID (..),
    Vector2 (..),
  )
import Godot.Variant (Variant (..))
import Simula.Wayland.Perf
  ( noteImport,
    notePixelCopy,
    notePresent,
  )
import Simula.Wayland.Present
  ( Imported (importedImage, importedOpaque, importedTexture),
    Written (writtenRing),
    destroyRing,
    freeImported,
    importBuffer,
    newRing,
    publish,
    ringSize,
    unlockLater,
    writeRing,
  )
import Simula.Wayland.Stack
  ( cooldownAfter,
    describeCopyReport,
    describeDmabuf,
    noteCopy,
    uvScale,
  )
import Simula.Wayland.Types
  ( Fence (..),
    Server (..),
    Shown (..),
    State (..),
    View (..),
    Window (..),
    WindowId,
    findWindow,
    measure,
    modifyWindow,
    notePerf,
    readState,
    say,
    takeFromWindow,
    withWindow,
  )
import Simula.Wayland.Vulkan
  ( Image (..),
  )
import Simula.Window
  ( logicalSize,
    pixelsPerMeter,
    quadSize,
    surfaceUnits,
  )
import UnliftIO.IORef
  ( readIORef,
    writeIORef,
  )
import Wlroots.Buffer
  ( Box (Box),
    Buffer,
    CopyFailure,
    Dmabuf (dmabufHeight, dmabufWidth),
    bufferDestroy,
    bufferDmabuf,
    bufferLock,
    bufferSize,
    bufferTryCopyBgra,
    bufferUnlock,
    closeFenceFd,
    describeCopyFailure,
    dmabufFenceFd,
    dmabufReady,
    dmabufTryCopyBgra,
  )
import Wlroots.Compositor
  ( Surface,
    surfaceSize,
  )
import Wlroots.SyncObj
  ( fenceSignalled,
  )
import Wlroots.Wayland
  ( Listener,
    addReadable,
    listen,
    removeSource,
    unlisten,
  )

-- | Gives up what the window shows: its images, the DMA-BUFs it has made images,
-- and the buffers it holds.
dropView :: Server -> WindowId -> GodotM ()
dropView w identifier = do
  dropped <- takeFromWindow w identifier $ \x ->
    (x {windowView = Nothing, windowImports = [], windowOpaque = False}, (windowView x, windowImports x))
  forM_ dropped $ \(view, imports) -> do
    -- The texture lets go of the images first, so that Godot has no views of them
    -- left to free when they are freed
    forM_ view $ \shown -> texture2DRDSetTextureRdRid (viewTexture shown) (RID 0)
    mapM_ (destroyRing (presenter w)) (view >>= viewRing)
    forgetImports w imports
  releaseBuffer w identifier
  releaseReading w identifier
  releaseFence w identifier

-- | Stops waiting for the fence of the window, and lets go of the buffers which were kept for it.
releaseFence :: (MonadIO m) => Server -> WindowId -> m ()
releaseFence w identifier = do
  held <- takeFromWindow w identifier (\x -> (x {windowFence = Nothing, windowReady = Nothing, windowAcquire = Nothing}, (windowFence x, windowReady x, windowAcquire x)))
  forM_ held $ \(fence, ready, acquire) -> do
    forM_ acquire (closeFenceFd . snd)
    forM_ fence $ \(Fence buffer fd source) -> removeSource source >> closeFenceFd fd >> bufferUnlock buffer
    forM_ ready bufferUnlock

forgetImports :: (MonadIO m) => Server -> [(Ptr Buffer, Imported, Listener)] -> m ()
forgetImports w imports = forM_ imports $ \(_, imported, listener) -> do
  unlisten listener
  freeImported (presenter w) imported

-- | Lets go of the buffer which the window holds, so that the client may draw on
-- it again.
releaseBuffer :: (MonadIO m) => Server -> WindowId -> m ()
releaseBuffer w identifier = do
  held <- takeFromWindow w identifier (\x -> (x {windowBuffer = Nothing}, windowBuffer x))
  mapM_ (mapM_ bufferUnlock) held

-- | Lets go of the DMA-BUF which the GPU reads, once Godot cannot be reading it
-- any more.
releaseReading :: (MonadIO m) => Server -> WindowId -> m ()
releaseReading w identifier = do
  reading <- takeFromWindow w identifier (\x -> (x {windowReading = Nothing}, windowReading x))
  mapM_ (mapM_ (unlockLater (presenter w))) reading

-- | Shows what the client has committed. A buffer whose fence has finished while it was waited for
-- (see 'awaitFence') is shown first, even if the client has committed a newer one since: the newer
-- one is the same kind of frame, still being drawn.
upload :: Server -> WindowId -> GodotM ()
upload w identifier = withWindow w identifier $ \window ->
  case (windowDirty window, windowShown window, windowBuffer window) of
    (True, Just shown, Just newest) -> do
      let current = fromMaybe newest (windowReady window)
      attributes <- bufferDmabuf current
      (done, ms) <- measure w $ case attributes of
        Just dmabuf -> presentDmabuf w identifier shown current dmabuf (isJust (windowReady window))
        Nothing -> presentShared w identifier shown current "shared memory buffer" (bufferTryCopyBgra current) >> pure True
      -- A frame which cannot be shown yet is tried again with the next one
      when done $ do
        notePerf w (notePresent ms)
        forM_ (windowReady window) $ \ready -> do
          -- The lock which the buffer was waited with passes to the GPU when it was imported, and
          -- is let go of otherwise
          now <- readState w
          let reading = findWindow identifier (windows now) >>= windowReading
          when (reading /= Just ready) (bufferUnlock ready)
          modifyWindow w identifier (\x -> x {windowReady = Nothing})
        if maybe True (== newest) (windowReady window)
          then modifyWindow w identifier (\x -> x {windowDirty = False})
          else -- The newer buffer is still to be shown, so its fence is waited for now, and not in the next frame
            bufferDmabuf newest >>= mapM_ (\dmabuf -> takeAcquire w identifier newest >>= awaitFence w identifier newest dmabuf)
    _ -> forM_ (windowReady window) $ \ready -> do
      -- Nothing is to be shown any more (the window is not, or what was waited for was shown)
      bufferUnlock ready
      modifyWindow w identifier (\x -> x {windowReady = Nothing})

-- | What the window shows now, if anything.
viewOf :: (MonadIO m) => Server -> WindowId -> m (Maybe View)
viewOf w identifier = do
  s <- readState w
  pure (findWindow identifier (windows s) >>= windowView)

-- | The size in units which wlroots made of the latest commit of the surface, if it tells one.
surfaceUnitsOf :: (MonadIO m) => Ptr Surface -> m (Maybe (Int, Int))
surfaceUnitsOf surface = do
  (width, height) <- surfaceSize surface
  pure (if width >= 1 && height >= 1 then Just (width, height) else Nothing)

-- | The size in units of the surface of the window, whatever the commit made it: the size of the
-- buffer divided by its scale, or the size a viewport gives. Worked out from the buffer given if
-- wlroots told none.
unitsOf :: (MonadIO m) => Server -> WindowId -> (Int, Int) -> Int -> m (Int, Int)
unitsOf w identifier size scale = do
  s <- readState w
  pure (surfaceUnits (findWindow identifier (windows s) >>= windowUnits) scale size)

-- | The scale of the latest buffer of the window (see 'viewScale'), 1 for a window
-- which is not known.
scaleOf :: (MonadIO m) => Server -> WindowId -> m Int
scaleOf w identifier = do
  s <- readState w
  pure (maybe 1 windowScale (findWindow identifier (windows s)))

-- | What the view has to be made again when it changes: the size of the buffer and
-- its scale.
viewShape :: View -> ((Int, Int), (Int, Int))
viewShape view = (viewSize view, viewUnits view)

-- | For the log: the size in units a client gave a surface with a viewport, when it is not what its
-- buffer and the scale of it make.
describeUnits :: (Int, Int) -> Int -> (Int, Int) -> String
describeUnits size scale units
  | units == logicalSize scale size = ""
  | otherwise = ", " ++ show (fst units) ++ "x" ++ show (snd units) ++ " units as the client says"

-- | For the log: the scale of a buffer, if it is not 1.
describeScale :: Int -> String
describeScale scale
  | scale > 1 = " at a scale of " ++ show scale
  | otherwise = ""

-- | The texture of the view, or a new one for the material, made when it first
-- shows something.
textureOf :: Maybe View -> Shown -> GodotM Texture2DRD
textureOf view shown = case view of
  Just current -> pure (viewTexture current)
  Nothing -> do
    created <- newTexture2DRD
    shaderMaterialSetShaderParameter (shownMaterial shown) "tex" (VariantObject (Just (asObject created)))
    pure created

-- | Makes the quad as large as the window, in meters, and the material show the
-- first pixels of its texture, as many as the buffer has. The window is as large as
-- its size in units of the surface says (see 'logicalSize'), so a buffer with more
-- pixels per unit is sharper and not larger. The texture of a DMA-BUF may be wider
-- than the buffer.
showRegion :: Shown -> (Int, Int) -> (Int, Int) -> Int -> GodotM ()
showRegion shown (width, _) (unitsWide, unitsHigh) allocatedWidth = do
  let (meterWidth, meterHeight) = quadSize unitsWide unitsHigh pixelsPerMeter
  planeMeshSetSize (shownMesh shown) (Vector2 meterWidth meterHeight)
  shaderMaterialSetShaderParameter
    (shownMaterial shown)
    "uv_scale"
    (VariantVector2 (Vector2 (uvScale width allocatedWidth) 1))

-- | Shows a buffer whose pixels the CPU copies, given the copy: its damaged box
-- goes into the next image of the ring. That is a buffer in shared memory, or a
-- DMA-BUF which is not imported. The log says what the buffer is, and why a copy
-- which fails does (see 'noteCopyResult').
presentShared :: Server -> WindowId -> Shown -> Ptr Buffer -> String -> (Ptr Word8 -> Int -> Box -> GodotM (Either CopyFailure ())) -> GodotM ()
presentShared w identifier shown current what copy = do
  size@(width, height) <- bufferSize current
  scale <- scaleOf w identifier
  units <- unitsOf w identifier size scale
  old <- viewOf w identifier
  ring <- case old >>= viewRing of
    Just existing | ringSize existing == size -> pure (Just existing)
    stale -> do
      mapM_ (destroyRing (presenter w)) stale
      newRing (presenter w) width height
  texture <- textureOf old shown
  when (fmap viewShape old /= Just (size, units) || isNothing (old >>= viewRing)) $
    showRegion shown size units width
  when (isNothing old) $ say ("[WAYLAND] Window " ++ show identifier ++ ": " ++ show width ++ "x" ++ show height ++ " pixels in shared memory" ++ describeScale scale ++ describeUnits size scale units)
  -- Pixels in shared memory are copied with an alpha of their own
  setOpaque w identifier shown False
  written <- maybe (pure Nothing) (`writeRing` copyAndNote size) ring
  shown' <- maybe (pure Nothing) (publish (presenter w)) written
  forM_ shown' (texture2DRDSetTextureRdRid texture)
  modifyWindow w identifier (\x -> x {windowView = Just (View texture size units (maybe ring (Just . writtenRing) written))})
  -- The pixels are in the image, so the client may have its buffer back
  releaseBuffer w identifier
  releaseReading w identifier
  where
    -- Copies, and tells the log how it went
    copyAndNote size destination stride box@(Box _ _ boxWidth boxHeight) = do
      (result, ms) <- measure w (copy destination stride box)
      when (isRight result) $ notePerf w (notePixelCopy ms (boxWidth * boxHeight * 4))
      noteCopyResult w identifier what size result
      pure (isRight result)

-- | Tells the log how a copy of pixels went, in a way which keeps a window which fails with
-- every frame from filling it: see 'noteCopy'. A window whose copies fail is never
-- silent, as it shows nothing.
noteCopyResult :: Server -> WindowId -> String -> (Int, Int) -> Either CopyFailure () -> GodotM ()
noteCopyResult w identifier what size result = do
  before <- maybe 0 windowCopyFailures . findWindow identifier . windows <$> readState w
  let (after, report) = noteCopy before (isRight result)
  modifyWindow w identifier (\x -> x {windowCopyFailures = after})
  mapM_ (say . ("[WAYLAND] " ++)) (describeCopyReport identifier what size (either describeCopyFailure (const "") result) report)

-- | Shows a DMA-BUF: the GPU reads the memory of the client, which is kept
-- locked while it does. If the GPU of Godot cannot take the buffer, or the import
-- is switched off, the pixels are copied through the CPU instead. Returns False
-- when the client has not finished drawing, so that the frame has to wait. A buffer which has been
-- waited for ('awaitFence') is not asked again.
presentDmabuf :: Server -> WindowId -> Shown -> Ptr Buffer -> Dmabuf -> Bool -> GodotM Bool
presentDmabuf w identifier shown current attributes awaited = do
  working <- readIORef (importWorks w)
  -- A client which draws with a GPU commits before the GPU is done. Showing the
  -- buffer then would show a frame which is half drawn.
  explicit <- takeAcquire w identifier current
  finished <- case (awaited, explicit) of
    (True, found) -> mapM_ closeFenceFd found >> pure True
    (False, Just fd) -> do
      signalled <- fenceSignalled fd
      when signalled (closeFenceFd fd)
      pure signalled
    (False, Nothing) -> dmabufReady attributes
  if not finished
    then awaitFence w identifier current attributes explicit >> pure False
    else
      if copyOnly w || not working
        then copyDmabuf
        else importAndShow
  where
    -- Memory of a GPU is read slowly by the CPU, as slowly as a few megabytes per
    -- second, which would hold up the whole game. So a window which is slow to copy
    -- is copied less often.
    copyDmabuf = do
      waiting <- takeFromWindow w identifier (\x -> (x {windowCooldown = max 0 (windowCooldown x - 1)}, windowCooldown x))
      if fromMaybe 0 waiting > 0
        then pure False
        else do
          began <- liftIO getMonotonicTimeNSec
          presentShared w identifier shown current (describeDmabuf attributes) (dmabufTryCopyBgra attributes)
          end <- liftIO getMonotonicTimeNSec
          modifyWindow w identifier (\x -> x {windowCooldown = cooldownAfter (fromIntegral (end - began) / 1000000)})
          pure True
    importAndShow = do
      known <- maybe [] windowImports . findWindow identifier . windows <$> readState w
      imported <- case [imported | (buffer, imported, _) <- known, buffer == current] of
        found : _ -> pure (Just found)
        [] -> importBuffer (presenter w) attributes >>= either refused kept
      maybe copyDmabuf showImported imported
    refused reason = do
      say ("[WAYLAND] " ++ reason ++ "; DMA-BUFs are copied through the CPU from now on")
      writeIORef (importWorks w) False
      pure Nothing
    kept fresh = do
      signal <- bufferDestroy current
      listener <- listen signal (\(_ :: Ptr ()) -> forgetImport w identifier current)
      modifyWindow w identifier (\x -> x {windowImports = (current, fresh, listener) : windowImports x})
      pure (Just fresh)
    showImported image = do
      old <- viewOf w identifier
      -- The images in shared memory are not needed any more
      mapM_ (destroyRing (presenter w)) (old >>= viewRing)
      texture <- textureOf old shown
      scale <- scaleOf w identifier
      let size = (dmabufWidth attributes, dmabufHeight attributes)
      units <- unitsOf w identifier size scale
      when (isNothing old) $ say ("[WAYLAND] Window " ++ show identifier ++ ": " ++ show (fst size) ++ "x" ++ show (snd size) ++ " pixels as a DMA-BUF" ++ describeScale scale ++ describeUnits size scale units)
      when (fmap viewShape old /= Just (size, units) || isJust (old >>= viewRing)) $
        showRegion shown size units (imageWidth (importedImage image))
      texture2DRDSetTextureRdRid texture (importedTexture image)
      notePerf w noteImport
      setOpaque w identifier shown (importedOpaque image)
      -- The buffer is what the GPU reads now, and a lock passes to it: the one which the window held
      -- for the commit, or, for a buffer which was waited for (see 'awaitFence'), the one which it was
      -- waited with. Not both: a buffer which was waited for is the newest one when nothing has been
      -- committed since, so it is held for the commit as well, and that lock is let go of with the
      -- next commit, as that of any buffer is. If it passed too, a lock would be left, and the buffer
      -- would never be let go of: the client, which uses its buffers in turn, would wait for it
      -- for good and stop drawing. The one before it may go once the frames which could still read it
      -- are over, unless it is the same.
      previous <- takeFromWindow w identifier $ \x ->
        (x {windowView = Just (View texture size units Nothing), windowReading = Just current, windowBuffer = if not awaited && windowBuffer x == Just current then Nothing else windowBuffer x}, windowReading x)
      forM_ (join previous) $ \before ->
        if before == current
          then bufferUnlock before
          else unlockLater (presenter w) before
      pure True

-- | A buffer which the client has not finished drawing on is not shown, and is not let go of
-- either: its fence is put on the event loop, and once it is signalled the buffer is the one
-- which is shown next. Waiting only for the newest buffer of the client does not work for one
-- which commits a new buffer every frame, as every one of them is still being drawn on when it
-- is looked at, and is let go of when the next comes. Only one fence is waited for at a time, so
-- that the buffers which are locked are few.
awaitFence :: Server -> WindowId -> Ptr Buffer -> Dmabuf -> Maybe Int -> GodotM ()
awaitFence w identifier current attributes explicit = do
  waiting <- maybe False (isJust . windowFence) . findWindow identifier . windows <$> readState w
  if waiting
    then -- One fence at a time: the acquire point is kept for when the wait is over
      forM_ explicit $ \fd -> modifyWindow w identifier (\x -> x {windowAcquire = Just (current, fd)})
    else do
      -- The fence of the client when it uses explicit synchronization, the fences of the buffer if not
      found <- maybe (dmabufFenceFd attributes) (pure . Just) explicit
      forM_ found $ \fd -> do
        bufferLock current
        source <- addReadable (loop w) fd (fenceFinished w identifier current fd)
        case source of
          Just watched -> modifyWindow w identifier (\x -> x {windowFence = Just (Fence current fd watched)})
          Nothing -> bufferUnlock current >> closeFenceFd fd

-- | The acquire point which the buffer came with, if its client uses explicit synchronization. The
-- caller has the descriptor from then on, and closes it.
takeAcquire :: Server -> WindowId -> Ptr Buffer -> GodotM (Maybe Int)
takeAcquire w identifier buffer =
  join
    <$> takeFromWindow
      w
      identifier
      ( \x -> case windowAcquire x of
          Just (acquired, fd) | acquired == buffer -> (x {windowAcquire = Nothing}, Just fd)
          _ -> (x, Nothing)
      )

-- | The fence which was waited for is signalled, so the buffer is the next to show. It is not
-- looked at again after this: once the buffer is imported, the fences which the kernel keeps for it
-- include those of the jobs of the engine which draws with it, which are never all over when it
-- is looked at.
fenceFinished :: Server -> WindowId -> Ptr Buffer -> Int -> GodotM ()
fenceFinished w identifier buffer fd = do
  taken <- takeFromWindow w identifier $ \x -> (x {windowFence = Nothing}, windowFence x)
  forM_ (join taken) $ \(Fence _ _ source) -> removeSource source
  closeFenceFd fd
  -- A window which is gone has no one to show it to
  present <- isJust . findWindow identifier . windows <$> readState w
  if present
    then do
      older <- takeFromWindow w identifier $ \x -> (x {windowReady = Just buffer}, windowReady x)
      forM_ (join older) bufferUnlock
    else bufferUnlock buffer

-- | The buffer has been destroyed, so the image which was made of it is not
-- needed any more.
forgetImport :: Server -> WindowId -> Ptr Buffer -> GodotM ()
forgetImport w identifier buffer = do
  gone <- takeFromWindow w identifier $ \x ->
    let (destroyed, kept) = partition (\(candidate, _, _) -> candidate == buffer) (windowImports x)
     in (x {windowImports = kept}, destroyed)
  mapM_ (forgetImports w) gone

-- | Makes the material ignore the alpha of its texture, or not. A DMA-BUF of a
-- format without alpha has an unused byte where the alpha would be, and nothing
-- says what is in it.
setOpaque :: Server -> WindowId -> Shown -> Bool -> GodotM ()
setOpaque w identifier shown wanted = do
  previous <- takeFromWindow w identifier (\x -> (x {windowOpaque = wanted}, windowOpaque x))
  when (previous == Just (not wanted)) $
    shaderMaterialSetShaderParameter (shownMaterial shown) "opaque" (VariantBool wanted)
