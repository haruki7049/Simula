-- | Shows the pixels of a window to Godot without making any object of the engine
-- for a frame.
--
-- A window has a ring of images which live in memory the CPU can write. A commit
-- of the client is copied into the next image, and that image becomes the texture
-- of the window. Only the box which the client has damaged is copied, so a window
-- of which a corner changes costs a corner. The images are shared with Godot as
-- they are: Godot never copies them, and Haskell never allocates anything of
-- the size of a frame.
module Simula.Wayland.Present
  ( -- * The frames
    Presenter,
    newPresenter,
    advanceFrame,
    drainGraveyard,

    -- * The images of a window
    Ring,
    ringSize,
    newRing,
    destroyRing,
    addDamage,
    writeRing,

    -- * DMA-BUFs
    Imported (..),
    importBuffer,
    freeImported,
    unlockLater,
  )
where

import Control.Monad (forM_)
import Data.Word (Word32, Word8)
import Foreign.Ptr (Ptr)
import Godot.ClassTypes (RenderingDevice)
import Godot.Classes.R
  ( renderingDeviceFreeRid,
    renderingDeviceTextureCreateFromExtension,
  )
import Godot.Core (GodotM, MonadIO (..), RID (..))
import Godot.Enumeration (flags)
import Godot.Enums.R (RenderingDeviceDataFormat (..), RenderingDeviceTextureSamples (..), RenderingDeviceTextureType (..), RenderingDeviceTextureUsageBits (..))
import Simula.Wayland.Damage (Damage)
import Simula.Wayland.Damage qualified as Damage
import Simula.Wayland.Graveyard (Graveyard)
import Simula.Wayland.Graveyard qualified as Graveyard
import Simula.Wayland.Vulkan
import System.IO (hPutStrLn, stderr)
import UnliftIO.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef)
import Wlroots.Buffer
  ( Box (..),
    Buffer,
    Dmabuf (..),
    Plane (..),
    bufferUnlock,
  )

-- | What is needed to hand images to Godot.
data Presenter = Presenter
  { -- | The @RenderingDevice@ of Godot
    device :: RenderingDevice,
    -- | The things to free in a later frame
    graveyard :: IORef (Graveyard (GodotM ()))
  }

newPresenter :: (MonadIO m) => RenderingDevice -> m Presenter
newPresenter rd = Presenter rd <$> newIORef Graveyard.empty

-- | The frames which Godot may still be drawing with an image, after it has been
-- given up. Godot keeps two frames in flight, and frees its own textures with a
-- delay as well. Freeing an image which the GPU still uses can crash, so this is
-- generous.
imageFrames :: Int
imageFrames = 8

-- | The frames after which the GPU is done with a buffer which a newer one has
-- replaced: Godot keeps two frames in flight, and the buffer was last read by the
-- frame before the one which switched. A client has only a few buffers, so
-- holding one longer than needed slows the client down: with three buffers and a
-- hold of eight frames, a client could draw at one third of the rate of Godot.
bufferFrames :: Int
bufferFrames = 2

-- | Call it once per frame: frees what has been given up long enough ago.
advanceFrame :: Presenter -> GodotM ()
advanceFrame presenter = atomicModifyIORef' (graveyard presenter) Graveyard.tick >>= sequence_

-- | Runs the action after the given number of frames.
bury :: (MonadIO m) => Presenter -> Int -> GodotM () -> m ()
bury presenter frames action = modifyIORef' (graveyard presenter) (Graveyard.bury frames action)

-- | Frees everything which was given up, whatever the frame. Waits for the GPU
-- first.
drainGraveyard :: Presenter -> GodotM ()
drainGraveyard presenter = do
  waitIdle
  entries <- atomicModifyIORef' (graveyard presenter) (\buried -> (Graveyard.empty, Graveyard.contents buried))
  sequence_ entries

-- Rings -----------------------------------------------------------------------

-- | An image, and the texture which Godot has made of it.
data Slot = Slot
  { slotImage :: Image,
    slotTexture :: RID
  }

data Ring = Ring
  { ringWidth :: Int,
    ringHeight :: Int,
    ringSlots :: [Slot],
    -- | Which of the images lack what
    ringDamage :: Damage
  }

-- | The width and the height in pixels of the images.
ringSize :: Ring -> (Int, Int)
ringSize ring = (ringWidth ring, ringHeight ring)

-- | The number of images. A window is written once per frame, so the image which
-- is written was shown three frames ago, and Godot, which keeps two frames in
-- flight, is done with it. Two images would not do: the one before the shown one
-- may still be read.
ringLength :: Int
ringLength = 3

-- | A texture of Godot made of the image, which it samples.
makeTexture :: Presenter -> Image -> Int -> GodotM (Maybe RID)
makeTexture presenter image height = do
  rid <-
    renderingDeviceTextureCreateFromExtension
      (device presenter)
      RenderingDeviceTextureType2d
      RenderingDeviceDataFormatB8g8r8a8Unorm
      RenderingDeviceTextureSamples1
      (flags [RenderingDeviceTextureUsageBitsSamplingBit, RenderingDeviceTextureUsageBitsCanCopyFromBit])
      (fromIntegral (imageHandle image))
      (fromIntegral (imageWidth image))
      (fromIntegral height)
      1
      1
      1
  pure (if rid == RID 0 then Nothing else Just rid)

makeSlot :: Presenter -> Int -> Int -> GodotM (Maybe Slot)
makeSlot presenter width height = do
  made <- newHostImage width height
  case made of
    Left code -> do
      complain ("an image of " ++ show width ++ "x" ++ show height ++ " could not be made (code " ++ show code ++ ")")
      pure Nothing
    Right image -> do
      texture <- makeTexture presenter image height
      case texture of
        Nothing -> do
          complain "Godot would not make a texture of an image"
          destroyImage image
          pure Nothing
        Just rid -> pure (Just (Slot image rid))

complain :: (MonadIO m) => String -> m ()
complain reason = liftIO (hPutStrLn stderr ("[simula] " ++ reason))

-- | The images for a window of the given size, all of them lacking everything.
-- Nothing if there is not memory for them.
newRing :: Presenter -> Int -> Int -> GodotM (Maybe Ring)
newRing presenter width height = go ringLength []
  where
    go 0 slots = pure (Just (Ring width height (reverse slots) (Damage.fresh ringLength (Box 0 0 width height))))
    go n slots = do
      made <- makeSlot presenter width height
      case made of
        Just slot -> go (n - 1 :: Int) (slot : slots)
        Nothing -> do
          forM_ slots (giveUp presenter)
          pure Nothing

giveUp :: (MonadIO m) => Presenter -> Slot -> m ()
giveUp presenter slot = do
  freeTexture presenter (slotTexture slot)
  bury presenter imageFrames (destroyImage (slotImage slot))

-- | Gives the images up. Godot may be drawing with them for a few frames more.
destroyRing :: (MonadIO m) => Presenter -> Ring -> m ()
destroyRing presenter ring = forM_ (ringSlots ring) (giveUp presenter)

-- | Notes that the client has changed the box. Every image lacks it now.
addDamage :: Box -> Ring -> Ring
addDamage box ring = ring {ringDamage = Damage.damage box (ringDamage ring)}

-- | Brings the next image up to date, given how to copy a box of the latest frame
-- (to a destination with a stride in bytes). Returns the ring after that and the
-- texture of the image to show. Nothing if the frame has changed nothing, or the
-- copy failed.
writeRing :: (Monad m) => Ring -> (Ptr Word8 -> Int -> Box -> m Bool) -> m (Maybe (Ring, RID))
writeRing ring copy = case Damage.due (ringDamage ring) of
  Nothing -> pure Nothing
  Just (index, box) -> case drop index (ringSlots ring) of
    [] -> pure Nothing
    slot : _ -> do
      let image = slotImage slot
      copied <- copy (imagePixels image) (imagePitch image) box
      pure $
        if copied
          then Just (ring {ringDamage = Damage.written (ringDamage ring)}, slotTexture slot)
          else Nothing

-- DMA-BUFs --------------------------------------------------------------------

-- | A DMA-BUF of a client which has been made an image of the GPU. Nothing is
-- copied: the client and Godot use the same memory.
data Imported = Imported
  { importedImage :: Image,
    -- | The texture of Godot made of the image
    importedTexture :: RID,
    -- | Whether the format has no alpha, so that the unused byte must be ignored
    importedOpaque :: Bool
  }

-- | The FourCC codes of ARGB8888 and XRGB8888
argb8888, xrgb8888 :: Word32
argb8888 = 0x34325241
xrgb8888 = 0x34325258

-- | Imports the DMA-BUF. Only the linear layout in one plane is shown, which is
-- what the compositor offers to the clients. For a format without alpha the
-- caller has to show the image opaque, whatever its unused byte holds.
importBuffer :: Presenter -> Dmabuf -> GodotM (Either String Imported)
importBuffer presenter attributes = case showable attributes of
  Nothing -> pure (Left "only linear DMA-BUFs of one plane are shown")
  Just (Plane fd offset stride) -> do
    imported <- importDmabuf fd (dmabufWidth attributes) (dmabufHeight attributes) stride offset
    case imported of
      Left code -> pure (Left ("the DMA-BUF could not be imported (code " ++ show code ++ ")"))
      Right image -> do
        texture <- makeTexture presenter image (dmabufHeight attributes)
        case texture of
          Nothing -> do
            destroyImage image
            pure (Left "Godot would not make a texture of the DMA-BUF")
          Just rid -> pure (Right (Imported image rid (dmabufFormat attributes == xrgb8888)))

-- | The plane of a DMA-BUF which can be imported.
showable :: Dmabuf -> Maybe Plane
showable attributes = case dmabufPlanes attributes of
  [plane]
    | dmabufModifier attributes == 0 && dmabufFormat attributes `elem` [argb8888, xrgb8888] -> Just plane
  _ -> Nothing

-- | Gives the image up. Godot may be drawing with it for a few frames more.
freeImported :: (MonadIO m) => Presenter -> Imported -> m ()
freeImported presenter imported = do
  freeTexture presenter (importedTexture imported)
  bury presenter imageFrames (destroyImage (importedImage imported))

-- | Lets go of the lock on a buffer once the frames which may still read it are
-- over.
unlockLater :: (MonadIO m) => Presenter -> Ptr Buffer -> m ()
unlockLater presenter buffer = bury presenter bufferFrames (bufferUnlock buffer)

-- | Frees a texture of Godot after the frames which may still use it. Godot makes
-- views of a texture of its own accord, and frees them when the texture which
-- stands for it is changed; freeing the texture first would free the views too,
-- and Godot would then free them a second time, with an error.
freeTexture :: (MonadIO m) => Presenter -> RID -> m ()
freeTexture presenter rid =
  bury presenter textureFrames (renderingDeviceFreeRid (device presenter) rid)

-- | The frames to wait before a texture is freed, which is enough for Godot to have
-- let go of it.
textureFrames :: Int
textureFrames = 3
