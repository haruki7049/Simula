{-# LANGUAGE ForeignFunctionInterface #-}

-- | The buffers of the clients, for a compositor which has no renderer. The
-- program reads the pixels of a shared memory buffer itself, or takes the file
-- descriptor of a DMA-BUF to import it into the memory of its GPU.
module Wlroots.Buffer
  ( -- * Buffers
    Buffer,
    surfaceBuffer,
    surfaceTakeKept,
    bufferLock,
    bufferUnlock,
    bufferSize,
    bufferDestroy,

    -- * Shared memory
    Shm,
    shmCreate,
    Box (..),
    surfaceDamage,
    surfaceOpaque,
    bufferCopyBgra,
    bufferTryCopyBgra,
    CopyFailure (..),
    describeCopyFailure,

    -- * DMA-BUF
    LinuxDmabuf,
    linuxDmabufCreate,
    Dmabuf (..),
    Plane (..),
    bufferDmabuf,
    dmabufReady,
    dmabufCopyBgra,
    dmabufTryCopyBgra,
  )
where

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bits (shiftR, (.&.))
import Data.Either (isRight)
import Data.Int (Int64)
import Data.Word (Word32, Word64, Word8)
import Foreign.C.Error (Errno (..), errnoToIOError)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Wlroots.Compositor (Surface)
import Wlroots.Wayland (Display, Signal)

-- | @struct wlr_buffer@
data Buffer

-- | @struct wlr_shm@
data Shm

-- | @struct wlr_linux_dmabuf_v1@
data LinuxDmabuf

-- | A box of pixels: the position, then the width and the height.
data Box = Box
  { boxX :: Int,
    boxY :: Int,
    boxWidth :: Int,
    boxHeight :: Int
  }
  deriving (Eq, Show)

foreign import ccall unsafe "hswlr_surface_buffer"
  c_surfaceBuffer :: Ptr Surface -> IO (Ptr Buffer)

-- | The buffer which the surface shows, if there is one. wlroots lets go of it
-- as soon as the listeners of the commit have run, so it can only be used inside
-- of them, unless it is locked with 'bufferLock'.
surfaceBuffer :: (MonadIO m) => Ptr Surface -> m (Maybe (Ptr Buffer))
surfaceBuffer surface = liftIO $ do
  buffer <- c_surfaceBuffer surface
  pure (if buffer == nullPtr then Nothing else Just buffer)

foreign import ccall unsafe "hswlr_surface_take_kept"
  c_surfaceTakeKept :: Ptr Surface -> IO (Ptr Buffer)

-- | The buffer which 'compositorKeepBuffers' kept last for the surface, locked for
-- the caller, who has to unlock it with 'bufferUnlock' once it is done
-- with it. Nothing if there is none. The surface is not kept any more after this,
-- so a surface whose commits are heard of already takes it to let its buffers go.
surfaceTakeKept :: (MonadIO m) => Ptr Surface -> m (Maybe (Ptr Buffer))
surfaceTakeKept surface = liftIO $ do
  buffer <- c_surfaceTakeKept surface
  pure (if buffer == nullPtr then Nothing else Just buffer)

foreign import ccall unsafe "wlr_buffer_lock"
  c_bufferLock :: Ptr Buffer -> IO (Ptr Buffer)

-- | Keeps the buffer alive, and unreleased to the client, until it is unlocked.
bufferLock :: (MonadIO m) => Ptr Buffer -> m ()
bufferLock buffer = liftIO $ void (c_bufferLock buffer)

-- Safe: the destruction of the buffer emits a signal, which a Haskell listener may hear.
foreign import ccall safe "wlr_buffer_unlock"
  c_bufferUnlock :: Ptr Buffer -> IO ()

-- | Lets go of a lock. The buffer is released once nothing holds it.
bufferUnlock :: (MonadIO m) => Ptr Buffer -> m ()
bufferUnlock a = liftIO (c_bufferUnlock a)

foreign import ccall unsafe "hswlr_buffer_size"
  c_bufferSize :: Ptr Buffer -> Ptr CInt -> Ptr CInt -> IO ()

-- | The width and the height in pixels.
bufferSize :: (MonadIO m) => Ptr Buffer -> m (Int, Int)
bufferSize buffer = liftIO $
  alloca $ \width -> alloca $ \height -> do
    c_bufferSize buffer width height
    w <- fromIntegral <$> peek width
    h <- fromIntegral <$> peek height
    pure (w, h)

foreign import ccall unsafe "hswlr_buffer_destroy"
  c_bufferDestroy :: Ptr Buffer -> IO (Ptr (Signal ()))

-- | Emitted when the buffer is destroyed.
bufferDestroy :: (MonadIO m) => Ptr Buffer -> m (Ptr (Signal ()))
bufferDestroy a = liftIO (c_bufferDestroy a)

foreign import ccall unsafe "hswlr_shm_create"
  c_shmCreate :: Ptr Display -> IO (Ptr Shm)

-- | Creates the @wl_shm@ global, which offers ARGB8888 and XRGB8888.
shmCreate :: (MonadIO m) => Ptr Display -> m (Ptr Shm)
shmCreate a = liftIO (c_shmCreate a)

foreign import ccall unsafe "hswlr_surface_damage"
  c_surfaceDamage :: Ptr Surface -> Ptr CInt -> Ptr CInt -> Ptr CInt -> Ptr CInt -> IO CInt

-- | The box around what the last commit has damaged, in pixels of the buffer.
-- Nothing if it has damaged nothing. A commit which changes the size of the
-- buffer damages all of it.
surfaceDamage :: (MonadIO m) => Ptr Surface -> m (Maybe Box)
surfaceDamage surface = liftIO $
  alloca $ \x -> alloca $ \y -> alloca $ \width -> alloca $ \height -> do
    found <- c_surfaceDamage surface x y width height
    if found == 0
      then pure Nothing
      else do
        values <- mapM (fmap fromIntegral . peek) [x, y, width, height]
        case values of
          [bx, by, bw, bh] -> pure (Just (Box bx by bw bh))
          _ -> pure Nothing

foreign import ccall unsafe "hswlr_surface_opaque"
  c_surfaceOpaque :: Ptr Surface -> IO CInt

-- | Whether every pixel of the surface is opaque, so that it hides what is
-- behind it.
surfaceOpaque :: (MonadIO m) => Ptr Surface -> m Bool
surfaceOpaque surface = liftIO $ (/= 0) <$> c_surfaceOpaque surface

foreign import ccall unsafe "hswlr_buffer_copy_bgra"
  c_bufferCopyBgra :: Ptr Buffer -> Ptr Word8 -> Word32 -> CInt -> CInt -> CInt -> CInt -> IO CInt

-- | Why pixels could not be copied.
data CopyFailure
  = -- | The buffer is not memory which the program can read, for instance because it
    -- is not in shared memory
    CopyUnreadable
  | -- | The file descriptor of the buffer cannot be mapped, for the reason which the
    -- number of @errno@ says. The driver which made a DMA-BUF may not let the CPU map it.
    CopyCannotMap Int
  | -- | The format is not ARGB8888 or XRGB8888
    CopyUnknownFormat
  | -- | There is no memory for a row of pixels
    CopyOutOfMemory
  | -- | A DMA-BUF of this number of planes, where one is needed
    CopyPlanes Int
  | -- | A reason which the bindings do not know, by its number
    CopyUnknown Int
  deriving (Eq, Show)

-- | What a copy returned: 0 if it worked, else the reason in the lower byte and the
-- number of @errno@ above it.
copyResult :: CInt -> Either CopyFailure ()
copyResult 0 = Right ()
copyResult code = Left $ case code .&. 0xff of
  1 -> CopyUnreadable
  2 -> CopyCannotMap (fromIntegral (code `shiftR` 8))
  3 -> CopyUnknownFormat
  4 -> CopyOutOfMemory
  other -> CopyUnknown (fromIntegral other)

-- | The reason, in words, for a log.
describeCopyFailure :: CopyFailure -> String
describeCopyFailure failure = case failure of
  CopyUnreadable -> "the buffer is not memory which can be read"
  CopyCannotMap number -> "the memory of the buffer cannot be mapped (" ++ show (errnoToIOError "mmap" (Errno (fromIntegral number)) Nothing Nothing) ++ ")"
  CopyUnknownFormat -> "the format of the buffer is not ARGB8888 or XRGB8888"
  CopyOutOfMemory -> "there is no memory for a row of pixels"
  CopyPlanes planes -> "the buffer has " ++ show planes ++ " planes, and one is needed"
  CopyUnknown number -> "the reason " ++ show number ++ " is not known"

-- | Copies the box of the pixels of a shared memory buffer to the same place in
-- the destination, as the bytes B, G, R, A of every pixel. The destination
-- holds rows of the given stride in bytes. A buffer without alpha comes out
-- opaque. Returns False if the buffer cannot be read, for instance because it
-- is not in shared memory. 'bufferTryCopyBgra' says why.
bufferCopyBgra :: (MonadIO m) => Ptr Buffer -> Ptr Word8 -> Int -> Box -> m Bool
bufferCopyBgra buffer destination stride box = isRight <$> bufferTryCopyBgra buffer destination stride box

-- | Like 'bufferCopyBgra', but says why the copy failed.
bufferTryCopyBgra :: (MonadIO m) => Ptr Buffer -> Ptr Word8 -> Int -> Box -> m (Either CopyFailure ())
bufferTryCopyBgra buffer destination stride (Box x y width height) =
  liftIO $
    copyResult
      <$> c_bufferCopyBgra
        buffer
        destination
        (fromIntegral stride)
        (fromIntegral x)
        (fromIntegral y)
        (fromIntegral width)
        (fromIntegral height)

foreign import ccall unsafe "hswlr_linux_dmabuf_create"
  c_linuxDmabufCreate :: Ptr Display -> Word64 -> IO (Ptr LinuxDmabuf)

-- | Creates the @linux-dmabuf-v1@ global. It offers ARGB8888 and XRGB8888 in the
-- linear layout, to be allocated on the DRM device with the given number (the
-- @dev_t@ of its render node).
linuxDmabufCreate :: (MonadIO m) => Ptr Display -> Word64 -> m (Ptr LinuxDmabuf)
linuxDmabufCreate display device = liftIO (c_linuxDmabufCreate display device)

-- | One plane of a DMA-BUF.
data Plane = Plane
  { planeFd :: Int,
    planeOffset :: Int,
    planeStride :: Int
  }
  deriving (Eq, Show)

-- | The attributes of a DMA-BUF buffer.
data Dmabuf = Dmabuf
  { dmabufWidth :: Int,
    dmabufHeight :: Int,
    -- | The FourCC code of the format
    dmabufFormat :: Word32,
    dmabufModifier :: Word64,
    dmabufPlanes :: [Plane]
  }
  deriving (Eq, Show)

foreign import ccall unsafe "hswlr_buffer_dmabuf"
  c_bufferDmabuf :: Ptr Buffer -> Ptr Int64 -> IO CInt

-- | The attributes of the buffer, if it is a DMA-BUF. The file descriptors
-- belong to the buffer: duplicate one to keep it, since it is closed when the
-- buffer is destroyed.
bufferDmabuf :: (MonadIO m) => Ptr Buffer -> m (Maybe Dmabuf)
bufferDmabuf buffer = liftIO $
  allocaArray 17 $ \out -> do
    found <- c_bufferDmabuf buffer out
    if found == 0
      then pure Nothing
      else do
        values <- peekArray 17 out
        pure $ case values of
          width : height : format : modifier : count : planes ->
            Just
              Dmabuf
                { dmabufWidth = fromIntegral width,
                  dmabufHeight = fromIntegral height,
                  dmabufFormat = fromIntegral format,
                  dmabufModifier = fromIntegral modifier,
                  dmabufPlanes = take (fromIntegral count) (triples planes)
                }
          _ -> Nothing
  where
    triples (fd : offset : stride : rest) =
      Plane (fromIntegral fd) (fromIntegral offset) (fromIntegral stride) : triples rest
    triples _ = []

foreign import ccall unsafe "hswlr_dmabuf_ready"
  c_dmabufReady :: CInt -> IO CInt

-- | Whether whoever draws on the DMA-BUF has finished, so that its contents are
-- the frame the client meant to show. A client which draws with a GPU commits
-- before the GPU is done, and the kernel keeps the fence of the drawing with the
-- buffer. A buffer which cannot say, as on a kernel without that, counts as done.
dmabufReady :: (MonadIO m) => Dmabuf -> m Bool
dmabufReady attributes = liftIO $ case dmabufPlanes attributes of
  Plane fd _ _ : _ -> (/= 0) <$> c_dmabufReady (fromIntegral fd)
  [] -> pure True

foreign import ccall safe "hswlr_dmabuf_copy_bgra"
  c_dmabufCopyBgra ::
    CInt -> Word32 -> Word32 -> Word32 -> CInt -> CInt -> Ptr Word8 -> Word32 -> CInt -> CInt -> CInt -> CInt -> IO CInt

-- | Copies the box of the pixels of a linear DMA-BUF to the same place in the
-- destination, like 'bufferCopyBgra' does for shared memory. It maps the buffer, so
-- it works on any GPU whose memory the CPU can reach, and the access waits for
-- whoever is still drawing on it. Returns False if the buffer cannot be mapped or
-- has a format which is not ARGB8888 or XRGB8888. 'dmabufTryCopyBgra' says why.
dmabufCopyBgra :: (MonadIO m) => Dmabuf -> Ptr Word8 -> Int -> Box -> m Bool
dmabufCopyBgra attributes destination stride box = isRight <$> dmabufTryCopyBgra attributes destination stride box

-- | Like 'dmabufCopyBgra', but says why the copy failed. A driver which does not let
-- the CPU map the memory of a buffer, as RADV does not for the buffers of Vulkan, is a
-- reason.
dmabufTryCopyBgra :: (MonadIO m) => Dmabuf -> Ptr Word8 -> Int -> Box -> m (Either CopyFailure ())
dmabufTryCopyBgra attributes destination stride (Box x y width height) = liftIO $
  case dmabufPlanes attributes of
    [Plane fd offset rowBytes] ->
      copyResult
        <$> c_dmabufCopyBgra
          (fromIntegral fd)
          (dmabufFormat attributes)
          (fromIntegral offset)
          (fromIntegral rowBytes)
          (fromIntegral (dmabufWidth attributes))
          (fromIntegral (dmabufHeight attributes))
          destination
          (fromIntegral stride)
          (fromIntegral x)
          (fromIntegral y)
          (fromIntegral width)
          (fromIntegral height)
    planes -> pure (Left (CopyPlanes (length planes)))
