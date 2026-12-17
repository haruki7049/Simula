{-# LANGUAGE CApiFFI #-}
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
    dmabufFenceFd,
    closeFenceFd,
    dmabufCopyBgra,
    dmabufTryCopyBgra,
  )
where

#include <linux/dma-buf.h>
#include <poll.h>
#include <pixman.h>
#include <sys/ioctl.h>
#include <wlr/render/drm_format_set.h>
#include <wlr/render/dmabuf.h>
#include <wlr/types/wlr_buffer.h>
#include <wlr/types/wlr_compositor.h>
#include <wlr/types/wlr_linux_dmabuf_v1.h>
#include <wlr/types/wlr_shm.h>

import Control.Monad (void)
import Control.Monad.IO.Class (MonadIO (..))
import Data.Bits (shiftR, (.&.))
import Data.Either (isRight)
import Data.Int (Int32)
import Data.Word (Word32, Word64, Word8)
import Foreign.C.Error (Errno (..), errnoToIOError)
import Foreign.C.Types (CBool (..), CInt (..), CShort (..), CSize (..), CULong (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (withArray)
import Foreign.Marshal.Utils (fillBytes)
import Foreign.Ptr (FunPtr, Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import System.IO.Unsafe (unsafePerformIO)
import Wlroots.Compositor (Surface)
import Wlroots.Internal (guarded)
import Wlroots.Keeper (takeKept)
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

-- | The buffer which the surface shows, if there is one. wlroots lets go of it
-- as soon as the listeners of the commit have run, so it can only be used inside
-- of them, unless it is locked with 'bufferLock'.
surfaceBuffer :: (MonadIO m) => Ptr Surface -> m (Maybe (Ptr Buffer))
surfaceBuffer surface = liftIO $ do
  buffer <- peekByteOff surface #{offset struct wlr_surface, current.buffer}
  pure (if buffer == nullPtr then Nothing else Just buffer)

-- | The buffer which 'compositorKeepBuffers' kept last for the surface, locked for
-- the caller, who has to unlock it with 'bufferUnlock' once it is done
-- with it. Nothing if there is none. The surface is not kept any more after this,
-- so a surface whose commits are heard of already takes it to let its buffers go.
surfaceTakeKept :: (MonadIO m) => Ptr Surface -> m (Maybe (Ptr Buffer))
surfaceTakeKept surface = liftIO $ do
  buffer <- takeKept (castPtr surface)
  pure (if buffer == nullPtr then Nothing else Just (castPtr buffer))

foreign import capi unsafe "wlr/types/wlr_buffer.h wlr_buffer_lock"
  c_bufferLock :: Ptr Buffer -> IO (Ptr Buffer)

-- | Keeps the buffer alive, and unreleased to the client, until it is unlocked.
bufferLock :: (MonadIO m) => Ptr Buffer -> m ()
bufferLock buffer = liftIO $ void (c_bufferLock buffer)

-- Safe: the destruction of the buffer emits a signal, which a Haskell listener may hear.
foreign import capi safe "wlr/types/wlr_buffer.h wlr_buffer_unlock"
  c_bufferUnlock :: Ptr Buffer -> IO ()

-- | Lets go of a lock. The buffer is released once nothing holds it.
bufferUnlock :: (MonadIO m) => Ptr Buffer -> m ()
bufferUnlock a = liftIO (c_bufferUnlock a)

-- | The width and the height in pixels.
bufferSize :: (MonadIO m) => Ptr Buffer -> m (Int, Int)
bufferSize buffer = liftIO $ do
  width <- peekByteOff buffer #{offset struct wlr_buffer, width} :: IO CInt
  height <- peekByteOff buffer #{offset struct wlr_buffer, height} :: IO CInt
  pure (fromIntegral width, fromIntegral height)

-- | Emitted when the buffer is destroyed.
bufferDestroy :: (MonadIO m) => Ptr Buffer -> m (Ptr (Signal ()))
bufferDestroy buffer = pure (buffer `plusPtr` #{offset struct wlr_buffer, events.destroy})

foreign import capi unsafe "wlr/types/wlr_shm.h wlr_shm_create"
  c_shmCreate :: Ptr Display -> Word32 -> Ptr Word32 -> CSize -> IO (Ptr Shm)

-- | Creates the @wl_shm@ global, which offers ARGB8888 and XRGB8888, the two formats which
-- every client has to support.
shmCreate :: (MonadIO m) => Ptr Display -> m (Ptr Shm)
shmCreate display = liftIO $ withArray [formatArgb8888, formatXrgb8888] $ \formats -> c_shmCreate display 2 formats 2

-- | DRM_FORMAT_ARGB8888 and DRM_FORMAT_XRGB8888, as their FourCC codes.
formatArgb8888, formatXrgb8888 :: Word32
formatArgb8888 = 0x34325241
formatXrgb8888 = 0x34325258

foreign import capi unsafe "pixman.h pixman_region32_not_empty"
  c_regionNotEmpty :: Ptr () -> IO CInt

foreign import capi unsafe "pixman.h pixman_region32_extents"
  c_regionExtents :: Ptr () -> IO (Ptr ())

foreign import capi unsafe "pixman.h pixman_region32_contains_rectangle"
  c_regionContainsRectangle :: Ptr () -> Ptr () -> IO CInt

-- | The box around what the last commit has damaged, in pixels of the buffer.
-- Nothing if it has damaged nothing. A commit which changes the size of the
-- buffer damages all of it.
surfaceDamage :: (MonadIO m) => Ptr Surface -> m (Maybe Box)
surfaceDamage surface = liftIO $ do
  let region = surface `plusPtr` #{offset struct wlr_surface, buffer_damage}
  notEmpty <- c_regionNotEmpty region
  if notEmpty == 0
    then pure Nothing
    else do
      box <- c_regionExtents region
      x1 <- peekByteOff box #{offset pixman_box32_t, x1} :: IO Int32
      y1 <- peekByteOff box #{offset pixman_box32_t, y1} :: IO Int32
      x2 <- peekByteOff box #{offset pixman_box32_t, x2} :: IO Int32
      y2 <- peekByteOff box #{offset pixman_box32_t, y2} :: IO Int32
      pure (Just (Box (fromIntegral x1) (fromIntegral y1) (fromIntegral (x2 - x1)) (fromIntegral (y2 - y1))))

-- | Whether every pixel of the surface is opaque, so that it hides what is
-- behind it.
surfaceOpaque :: (MonadIO m) => Ptr Surface -> m Bool
surfaceOpaque surface = liftIO $
  allocaBytes #{size pixman_box32_t} $ \whole -> do
    width <- peekByteOff surface #{offset struct wlr_surface, current.width} :: IO Int32
    height <- peekByteOff surface #{offset struct wlr_surface, current.height} :: IO Int32
    pokeByteOff whole #{offset pixman_box32_t, x1} (0 :: Int32)
    pokeByteOff whole #{offset pixman_box32_t, y1} (0 :: Int32)
    pokeByteOff whole #{offset pixman_box32_t, x2} width
    pokeByteOff whole #{offset pixman_box32_t, y2} height
    overlap <- c_regionContainsRectangle (surface `plusPtr` #{offset struct wlr_surface, opaque_region}) whole
    pure (overlap == #{const PIXMAN_REGION_IN})

-- The copies of pixels are in C (cbits/hswlroots.c) for now: see the README.

-- Safe: it begins an access to the data of the buffer, which calls the implementation of the
-- buffer, and that may be Haskell.
foreign import ccall safe "hswlr_buffer_copy_bgra"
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

-- | @wlr_linux_dmabuf_v1_check_dmabuf_callback@
type CheckDmabuf = Ptr () -> Ptr () -> IO CBool

foreign import ccall "wrapper"
  wrapCheckDmabuf :: CheckDmabuf -> IO (FunPtr CheckDmabuf)

-- | Accepts the DMA-BUFs which are one plane of the linear layout, which is what
-- the compositor can show. Made once, and never freed: it is the same for every compositor.
{-# NOINLINE checkDmabuf #-}
checkDmabuf :: FunPtr CheckDmabuf
checkDmabuf = unsafePerformIO $ wrapCheckDmabuf $ \attributes _ -> guarded "dmabuf check" 0 $ do
  planes <- peekByteOff attributes #{offset struct wlr_dmabuf_attributes, n_planes} :: IO CInt
  modifier <- peekByteOff attributes #{offset struct wlr_dmabuf_attributes, modifier} :: IO Word64
  pure (if planes == 1 && modifier == linearModifier then 1 else 0)

-- | DRM_FORMAT_MOD_LINEAR
linearModifier :: Word64
linearModifier = 0

foreign import capi unsafe "wayland-util.h wl_array_init"
  c_arrayInit :: Ptr () -> IO ()

foreign import capi unsafe "wlr/types/wlr_linux_dmabuf_v1.h wlr_linux_dmabuf_feedback_add_tranche"
  c_feedbackAddTranche :: Ptr () -> IO (Ptr ())

foreign import capi unsafe "wlr/types/wlr_linux_dmabuf_v1.h wlr_linux_dmabuf_feedback_v1_finish"
  c_feedbackFinish :: Ptr () -> IO ()

foreign import capi unsafe "wlr/render/drm_format_set.h wlr_drm_format_set_add"
  c_formatSetAdd :: Ptr () -> Word32 -> Word64 -> IO CBool

foreign import capi unsafe "wlr/types/wlr_linux_dmabuf_v1.h wlr_linux_dmabuf_v1_create"
  c_linuxDmabufV1Create :: Ptr Display -> Word32 -> Ptr () -> IO (Ptr LinuxDmabuf)

foreign import capi unsafe "wlr/types/wlr_linux_dmabuf_v1.h wlr_linux_dmabuf_v1_set_check_dmabuf_callback"
  c_setCheckDmabufCallback :: Ptr LinuxDmabuf -> FunPtr CheckDmabuf -> Ptr () -> IO ()

-- | Creates the @linux-dmabuf-v1@ global. It offers ARGB8888 and XRGB8888 in the
-- linear layout, to be allocated on the DRM device with the given number (the
-- @dev_t@ of its render node).
linuxDmabufCreate :: (MonadIO m) => Ptr Display -> Word64 -> m (Ptr LinuxDmabuf)
linuxDmabufCreate display device = liftIO $
  allocaBytes #{size struct wlr_linux_dmabuf_feedback_v1} $ \feedback -> do
    fillBytes feedback 0 #{size struct wlr_linux_dmabuf_feedback_v1}
    pokeByteOff feedback #{offset struct wlr_linux_dmabuf_feedback_v1, main_device} device
    c_arrayInit (feedback `plusPtr` #{offset struct wlr_linux_dmabuf_feedback_v1, tranches})
    tranche <- c_feedbackAddTranche feedback
    if tranche == nullPtr
      then pure nullPtr
      else do
        pokeByteOff tranche #{offset struct wlr_linux_dmabuf_feedback_v1_tranche, target_device} device
        let formats = tranche `plusPtr` #{offset struct wlr_linux_dmabuf_feedback_v1_tranche, formats}
        _ <- c_formatSetAdd formats formatArgb8888 linearModifier
        _ <- c_formatSetAdd formats formatXrgb8888 linearModifier
        manager <- c_linuxDmabufV1Create display 4 feedback
        c_feedbackFinish feedback
        if manager == nullPtr then pure () else c_setCheckDmabufCallback manager checkDmabuf nullPtr
        pure manager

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

-- | The attributes of the buffer, if it is a DMA-BUF. The file descriptors
-- belong to the buffer: duplicate one to keep it, since it is closed when the
-- buffer is destroyed.
bufferDmabuf :: (MonadIO m) => Ptr Buffer -> m (Maybe Dmabuf)
bufferDmabuf buffer = liftIO $
  allocaBytes #{size struct wlr_dmabuf_attributes} $ \attributes -> do
    found <- c_bufferGetDmabuf buffer attributes
    if found == 0
      then pure Nothing
      else do
        width <- peekByteOff attributes #{offset struct wlr_dmabuf_attributes, width} :: IO Int32
        height <- peekByteOff attributes #{offset struct wlr_dmabuf_attributes, height} :: IO Int32
        format <- peekByteOff attributes #{offset struct wlr_dmabuf_attributes, format} :: IO Word32
        modifier <- peekByteOff attributes #{offset struct wlr_dmabuf_attributes, modifier} :: IO Word64
        count <- peekByteOff attributes #{offset struct wlr_dmabuf_attributes, n_planes} :: IO CInt
        planes <- mapM (plane attributes) [0 .. min 4 (fromIntegral count) - 1]
        pure $
          Just
            Dmabuf
              { dmabufWidth = fromIntegral width,
                dmabufHeight = fromIntegral height,
                dmabufFormat = format,
                dmabufModifier = modifier,
                dmabufPlanes = planes
              }
  where
    plane attributes index = do
      fd <- peekByteOff attributes (#{offset struct wlr_dmabuf_attributes, fd} + 4 * index) :: IO Int32
      offset <- peekByteOff attributes (#{offset struct wlr_dmabuf_attributes, offset} + 4 * index) :: IO Word32
      stride <- peekByteOff attributes (#{offset struct wlr_dmabuf_attributes, stride} + 4 * index) :: IO Word32
      pure (Plane (fromIntegral fd) (fromIntegral offset) (fromIntegral stride))

-- Safe: it calls the implementation of the buffer, which may be Haskell.
foreign import capi safe "wlr/types/wlr_buffer.h wlr_buffer_get_dmabuf"
  c_bufferGetDmabuf :: Ptr Buffer -> Ptr () -> IO CBool

foreign import capi unsafe "sys/ioctl.h ioctl"
  c_ioctl :: CInt -> CULong -> Ptr () -> IO CInt

foreign import capi unsafe "poll.h poll"
  c_poll :: Ptr () -> CULong -> CInt -> IO CInt

foreign import capi unsafe "unistd.h close"
  c_close :: CInt -> IO CInt

-- | Whether whoever draws on the DMA-BUF has finished, so that its contents are
-- the frame the client meant to show. A client which draws with a GPU commits
-- before the GPU is done, and the kernel keeps the fence of the drawing with the
-- buffer. A buffer which cannot say, as on a kernel without that, counts as done.
dmabufReady :: (MonadIO m) => Dmabuf -> m Bool
dmabufReady attributes = liftIO $ case dmabufPlanes attributes of
  Plane fd _ _ : _ -> fenceDone (fromIntegral fd)
  [] -> pure True
  where
    fenceDone fd = allocaBytes #{size struct dma_buf_export_sync_file} $ \request -> do
      fillBytes request 0 #{size struct dma_buf_export_sync_file}
      pokeByteOff request #{offset struct dma_buf_export_sync_file, flags} (#{const DMA_BUF_SYNC_READ} :: Word32)
      pokeByteOff request #{offset struct dma_buf_export_sync_file, fd} (-1 :: Int32)
      result <- c_ioctl fd #{const DMA_BUF_IOCTL_EXPORT_SYNC_FILE} request
      if result < 0
        then pure True
        else do
          syncFd <- peekByteOff request #{offset struct dma_buf_export_sync_file, fd} :: IO Int32
          waiting <- allocaBytes #{size struct pollfd} $ \watched -> do
            fillBytes watched 0 #{size struct pollfd}
            pokeByteOff watched #{offset struct pollfd, fd} syncFd
            pokeByteOff watched #{offset struct pollfd, events} (#{const POLLIN} :: CShort)
            c_poll watched 1 0
          _ <- c_close (fromIntegral syncFd)
          pure (waiting /= 0)

-- | The fence of whoever is drawing on the DMA-BUF, as a descriptor which can be read once the
-- drawing is finished (a sync file), for an event loop to watch. The caller closes it, with 'closeFenceFd'.
-- Nothing when the buffer cannot give it (it has not one plane, or the kernel cannot say).
dmabufFenceFd :: (MonadIO m) => Dmabuf -> m (Maybe Int)
dmabufFenceFd attributes = liftIO $ case dmabufPlanes attributes of
  Plane fd _ _ : _ -> allocaBytes #{size struct dma_buf_export_sync_file} $ \request -> do
    fillBytes request 0 #{size struct dma_buf_export_sync_file}
    pokeByteOff request #{offset struct dma_buf_export_sync_file, flags} (#{const DMA_BUF_SYNC_READ} :: Word32)
    pokeByteOff request #{offset struct dma_buf_export_sync_file, fd} (-1 :: Int32)
    result <- c_ioctl (fromIntegral fd) #{const DMA_BUF_IOCTL_EXPORT_SYNC_FILE} request
    if result < 0
      then pure Nothing
      else do
        syncFd <- peekByteOff request #{offset struct dma_buf_export_sync_file, fd} :: IO Int32
        pure (if syncFd < 0 then Nothing else Just (fromIntegral syncFd))
  [] -> pure Nothing

-- | Closes a descriptor which 'dmabufFenceFd' gave.
closeFenceFd :: (MonadIO m) => Int -> m ()
closeFenceFd fd = liftIO (void (c_close (fromIntegral fd)))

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
