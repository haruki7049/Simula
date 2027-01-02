{-# LANGUAGE PatternSynonyms #-}

-- | The Vulkan images which the compositor makes on the device of Godot. They
-- are in memory the CPU can reach, and Godot samples them as textures.
--
-- The handles of Godot's instance and device are wrapped, so every call here
-- goes to the device which Godot renders with.
module Simula.Wayland.Vulkan
  ( initVulkan,
    renderNode,
    waitIdle,
    Image (..),
    newHostImage,
    importDmabuf,
    destroyImage,
    probeDmabuf,
  )
where

import Control.Exception (SomeException, try)
import Control.Monad (unless, when)
import Control.Monad.IO.Class (MonadIO (..))
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Bits (shiftL, (.&.), (.|.))
import Data.Foldable (toList)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Maybe (listToMaybe)
import Data.Vector (Vector)
import Data.Word (Word32, Word64, Word8)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Simula.Wayland.MemoryChoice (Property (..), candidateTypes, hostImagePreferences)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Files (getFileStatus, isCharacterDevice, specialDeviceID)
import System.Posix.IO (closeFd, dup)
import System.Posix.Types (CDev (..), Fd (..))
import Vulkan.CStruct.Extends (Chain, pattern (:&))
import Vulkan.Core10
  ( DeviceMemory (..),
    Extent3D (..),
    Format (..),
    ImageAspectFlagBits (..),
    ImageCreateInfo (..),
    ImageLayout (..),
    ImageSubresource (..),
    ImageTiling (..),
    ImageType (..),
    ImageUsageFlagBits (..),
    MemoryAllocateInfo (..),
    MemoryPropertyFlagBits (..),
    MemoryPropertyFlags,
    MemoryRequirements (..),
    MemoryType (..),
    PhysicalDeviceMemoryProperties (..),
    SampleCountFlagBits (..),
    SharingMode (..),
    SubresourceLayout (..),
    pattern WHOLE_SIZE,
  )
import Vulkan.Core10 qualified as Vk
import Vulkan.Core11
  ( ExportMemoryAllocateInfo (..),
    ExternalMemoryHandleTypeFlagBits (..),
    ExternalMemoryImageCreateInfo (..),
    MemoryDedicatedAllocateInfo (..),
    PhysicalDeviceProperties2 (..),
  )
import Vulkan.Core11 qualified as Vk11
import Vulkan.Dynamic (DeviceCmds, InstanceCmds, initDeviceCmds, initInstanceCmds)
import Vulkan.Extensions.VK_EXT_physical_device_drm (PhysicalDeviceDrmPropertiesEXT (..))
import Vulkan.Extensions.VK_KHR_external_memory_fd
  ( ImportMemoryFdInfoKHR (..),
    MemoryFdPropertiesKHR (..),
    MemoryGetFdInfoKHR (..),
    getMemoryFdKHR,
    getMemoryFdPropertiesKHR,
  )
import Vulkan.Zero (zero)

-- | An image, with the memory behind it.
data Image = Image
  { imageHandle :: Word64,
    imageMemory :: Word64,
    -- | The first pixel, for an image which the CPU writes
    imagePixels :: Ptr Word8,
    -- | Bytes from one row to the next
    imagePitch :: Int,
    -- | The width of the image in pixels, which may exceed the width of what it
    -- shows
    imageWidth :: Int
  }

-- | The device of Godot, and what is known about its memory.
data Env = Env
  { envPhysical :: Vk.PhysicalDevice,
    envDevice :: Vk.Device,
    envMemory :: PhysicalDeviceMemoryProperties,
    -- | Whether the images of windows are put in memory of the GPU which the CPU can reach, if
    -- there is some (see "Simula.Wayland.MemoryChoice"). It is off by default: the images are
    -- only copied from, once, into a texture of the GPU, and memory of the system is quick for
    -- the CPU to write. @memory=device@ in @SIMULA_DEBUG@ turns it on, to compare.
    envPreferDeviceLocal :: Bool
  }

-- | Set once by 'initVulkan'.
envRef :: IORef (Maybe Env)
envRef = unsafePerformIO (newIORef Nothing)
{-# NOINLINE envRef #-}

-- | Runs the action on the device, or fails with 0 if 'initVulkan' has not
-- succeeded.
withEnv :: (Env -> ExceptT Int IO a) -> IO (Either Int a)
withEnv action = do
  env <- readIORef envRef
  case env of
    Nothing -> pure (Left 0)
    Just e -> runExceptT (action e)

-- | A step which fails with the code if it throws (Vulkan raises an exception
-- for every result which is not a success).
attempt :: Int -> IO a -> ExceptT Int IO a
attempt code action = ExceptT (either (\(_ :: SomeException) -> Left code) Right <$> try action)

-- | A step which fails with the code if there is nothing.
need :: Int -> Maybe a -> ExceptT Int IO a
need code = maybe (throwE code) pure

-- | Runs the cleanup if the steps fail.
unwind :: IO () -> ExceptT Int IO a -> ExceptT Int IO a
unwind cleanup (ExceptT steps) = ExceptT $ do
  result <- steps
  case result of
    Left _ -> cleanup
    Right _ -> pure ()
  pure result

-- | Takes over the device of Godot, given the handles of its instance, physical
-- device and device. Returns the reason if it fails.
initVulkan :: (MonadIO m) => Bool -> Ptr () -> Ptr () -> Ptr () -> m (Maybe Int)
initVulkan preferDeviceLocal instanceHandle physicalHandle deviceHandle = liftIO $ do
  result <- try @SomeException $ do
    instanceCmds <- initInstanceCmds (castPtr instanceHandle) :: IO InstanceCmds
    deviceCmds <- initDeviceCmds instanceCmds (castPtr deviceHandle) :: IO DeviceCmds
    let physical = Vk.PhysicalDevice (castPtr physicalHandle) instanceCmds
        device = Vk.Device (castPtr deviceHandle) deviceCmds
    memory <- Vk.getPhysicalDeviceMemoryProperties physical
    writeIORef envRef (Just (Env physical device memory preferDeviceLocal))
  pure (either (const (Just 1)) (const Nothing) result)

-- The DRM device -----------------------------------------------------------------

-- | The first render node of the system, for a device which is not on a DRM
-- device (software rendering). Clients may allocate on any device then.
firstRenderNode :: IO Word64
firstRenderNode = go [128 .. 191 :: Int]
  where
    go [] = pure 0
    go (i : rest) = do
      status <- try @SomeException (getFileStatus ("/dev/dri/renderD" ++ show i))
      case status of
        Right s | isCharacterDevice s -> let CDev d = specialDeviceID s in pure (fromIntegral d)
        _ -> go rest

-- | @makedev@ of Linux
makeDev :: Word64 -> Word64 -> Word64
makeDev major minor =
  ((major .&. 0xfffff000) `shiftL` 32)
    .|. ((major .&. 0xfff) `shiftL` 8)
    .|. ((minor .&. 0xffffff00) `shiftL` 12)
    .|. (minor .&. 0xff)

-- | The number of the DRM device which the GPU is on. If it is not on one, the
-- first render node there is, or 0 if there is none.
renderNode :: (MonadIO m) => m Word64
renderNode = liftIO $ do
  env <- readIORef envRef
  case env of
    Nothing -> firstRenderNode
    Just e -> do
      properties <-
        try @SomeException
          (Vk11.getPhysicalDeviceProperties2 (envPhysical e) :: IO (PhysicalDeviceProperties2 '[PhysicalDeviceDrmPropertiesEXT]))
      case properties of
        Right (PhysicalDeviceProperties2 (drm :& ()) _)
          | PhysicalDeviceDrmPropertiesEXT _ True _ _ major minor <- drm -> pure (makeDev (fromIntegral major) (fromIntegral minor))
        _ -> firstRenderNode

-- | Waits for the GPU to finish what it has been given. It may take long, so the
-- foreign call is a safe one, which lets the other threads of Haskell go on.
waitIdle :: (MonadIO m) => m ()
waitIdle = liftIO $ do
  env <- readIORef envRef
  case env of
    Nothing -> pure ()
    Just e -> do
      _ <- try @SomeException (Vk.deviceWaitIdleSafe (envDevice e))
      pure ()

-- Images --------------------------------------------------------------------------

-- The selectors of these records clash with each other, so they are matched by
-- position.
memoryTypesOf :: PhysicalDeviceMemoryProperties -> Vector MemoryType
memoryTypesOf (PhysicalDeviceMemoryProperties _ types _ _) = types

requiredSize :: MemoryRequirements -> Vk.DeviceSize
requiredSize (MemoryRequirements sz _ _) = sz

requiredTypes :: MemoryRequirements -> Word32
requiredTypes (MemoryRequirements _ _ bits) = bits

importableTypes :: MemoryFdPropertiesKHR -> Word32
importableTypes (MemoryFdPropertiesKHR bits) = bits

layoutOffset, layoutPitch :: SubresourceLayout -> Vk.DeviceSize
layoutOffset (SubresourceLayout off _ _ _ _) = off
layoutPitch (SubresourceLayout _ _ pitch _ _) = pitch

-- | What a memory type has, of what 'candidateTypes' looks at.
propertiesOf :: MemoryPropertyFlags -> [Property]
propertiesOf flags =
  [DeviceLocal | has MEMORY_PROPERTY_DEVICE_LOCAL_BIT]
    ++ [HostVisible | has MEMORY_PROPERTY_HOST_VISIBLE_BIT]
    ++ [HostCoherent | has MEMORY_PROPERTY_HOST_COHERENT_BIT]
  where
    has bit = flags .&. bit == bit

-- | Where the memory of the type is: of the GPU, or of the system, for the log.
describeType :: Env -> Word32 -> String
describeType env index = case drop (fromIntegral index) (toList (memoryTypesOf (envMemory env))) of
  MemoryType flags _ : _
    | DeviceLocal `elem` propertiesOf flags -> "memory of the GPU which the CPU can write (type " ++ show index ++ ")"
  _ -> "memory of the system (type " ++ show index ++ ")"

-- | Whether the log has told where the images of windows are.
reportedRef :: IORef Bool
reportedRef = unsafePerformIO (newIORef False)
{-# NOINLINE reportedRef #-}

-- | Tells the log, once, where the images of windows are.
reportOnce :: Env -> Word32 -> IO ()
reportOnce env index = do
  told <- readIORef reportedRef
  unless told $ do
    writeIORef reportedRef True
    hPutStrLn stderr ("[simula] The images of windows are in " ++ describeType env index)

-- | A memory type of the allowed ones which has all the flags.
findMemoryType :: Env -> Word32 -> MemoryPropertyFlags -> Maybe Word32
findMemoryType env allowed wanted =
  listToMaybe
    [ i
    | (i, MemoryType flags _) <- zip [0 ..] (toList (memoryTypesOf (envMemory env))),
      i < 32,
      allowed .&. (1 `shiftL` fromIntegral i) /= 0,
      flags .&. wanted == wanted
    ]

-- | A linear image of the format of an ARGB8888 pixel, which the GPU samples.
imageInfo :: Word32 -> Word32 -> Chain es -> ImageCreateInfo es
imageInfo width height next =
  ImageCreateInfo
    next
    zero
    IMAGE_TYPE_2D
    FORMAT_B8G8R8A8_UNORM -- the B, G, R, A bytes of a little-endian ARGB8888 pixel
    (Extent3D width height 1)
    1
    1
    SAMPLE_COUNT_1_BIT
    IMAGE_TILING_LINEAR
    (IMAGE_USAGE_SAMPLED_BIT .|. IMAGE_USAGE_TRANSFER_SRC_BIT)
    SHARING_MODE_EXCLUSIVE
    mempty
    IMAGE_LAYOUT_UNDEFINED

dmabufInfo :: Word32 -> Word32 -> ImageCreateInfo '[ExternalMemoryImageCreateInfo]
dmabufInfo width height =
  imageInfo width height (ExternalMemoryImageCreateInfo EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT :& ())

layoutOf :: Env -> Vk.Image -> IO SubresourceLayout
layoutOf env image = Vk.getImageSubresourceLayout (envDevice env) image (ImageSubresource IMAGE_ASPECT_COLOR_BIT 0 0)

destroyRaw :: Env -> Vk.Image -> IO ()
destroyRaw env image = Vk.destroyImage (envDevice env) image Nothing

-- | An image of the given size, with the memory mapped for good. Left is the
-- reason it could not be made.
newHostImage :: (MonadIO m) => Int -> Int -> m (Either Int Image)
newHostImage width height = liftIO $ withEnv $ \env -> do
  let device = envDevice env
  image <- attempt 1 (Vk.createImage device (imageInfo (fromIntegral width) (fromIntegral height) ()) Nothing)
  unwind (destroyRaw env image) $ do
    requirements <- liftIO (Vk.getImageMemoryRequirements device image)
    let types = [propertiesOf flags | MemoryType flags _ <- toList (memoryTypesOf (envMemory env))]
        candidates = candidateTypes types (requiredTypes requirements) (hostImagePreferences (envPreferDeviceLocal env))
    -- The memory of the GPU is little, so when it is used up the next type is tried
    (allocation, type_) <- allocateFirst device (requiredSize requirements) candidates
    liftIO (reportOnce env type_)
    unwind (Vk.freeMemory device allocation Nothing) $ do
      mapped <- attempt 3 $ do
        Vk.bindImageMemory device image allocation 0
        Vk.mapMemory device allocation 0 WHOLE_SIZE zero
      layout <- attempt 3 (layoutOf env image)
      let Vk.Image rawImage = image
          DeviceMemory rawMemory = allocation
      pure
        Image
          { imageHandle = rawImage,
            imageMemory = rawMemory,
            imagePixels = castPtr (mapped `plusPtr` fromIntegral (layoutOffset layout)),
            imagePitch = fromIntegral (layoutPitch layout),
            imageWidth = width
          }

-- | Allocates the memory in the first of the types which has it to give. Fails with 2 if there
-- is none.
allocateFirst :: Vk.Device -> Vk.DeviceSize -> [Word32] -> ExceptT Int IO (DeviceMemory, Word32)
allocateFirst _ _ [] = throwE 2
allocateFirst device size (type_ : rest) = ExceptT $ do
  made <- try @SomeException (Vk.allocateMemory device (MemoryAllocateInfo () size type_) Nothing)
  case made of
    Right allocation -> pure (Right (allocation, type_))
    Left _ -> runExceptT (allocateFirst device size rest)

-- | Imports a DMA-BUF of the linear layout, given its file descriptor, the size,
-- the stride in bytes and the offset. The descriptor is duplicated, so the caller
-- keeps its own. The rows of the image have to be as far apart as those of the
-- buffer. The image is as wide as the buffer if its rows then are, and otherwise
-- as wide as the stride says.
--
-- The width comes first as the driver may know the width of the buffer, from what
-- its exporter told about it: RADV refuses to import a buffer into a wider image,
-- and crashes afterwards.
importDmabuf :: (MonadIO m) => Int -> Int -> Int -> Int -> Int -> m (Either Int Image)
importDmabuf fd width height stride offset_ = liftIO $ withEnv $ \env -> importIn env fd width height stride offset_

-- | An image for a DMA-BUF whose rows are @stride@ bytes apart, of the first of the
-- widths which gives such rows, with that width. Fails with 4 if none does.
imageOfStride :: Env -> Int -> Int -> [Int] -> ExceptT Int IO (Vk.Image, Int)
imageOfStride _ _ _ [] = throwE 4
imageOfStride env height stride (width : rest) = do
  image <- attempt 3 (Vk.createImage (envDevice env) (dmabufInfo (fromIntegral width) (fromIntegral height)) Nothing)
  layout <- unwind (destroyRaw env image) (attempt 4 (layoutOf env image))
  if fromIntegral (layoutPitch layout) == stride
    then pure (image, width)
    else do
      liftIO (destroyRaw env image)
      imageOfStride env height stride rest

importIn :: Env -> Int -> Int -> Int -> Int -> Int -> ExceptT Int IO Image
importIn env fd width height stride offset_ = do
  let device = envDevice env
  when (stride `mod` 4 /= 0 || offset_ /= 0) (throwE 1)
  let fullWidth = stride `div` 4
  when (fullWidth < width) (throwE 2)
  (image, madeWidth) <- imageOfStride env height stride (width : [fullWidth | fullWidth /= width])
  unwind (destroyRaw env image) $ do
    requirements <- liftIO (Vk.getImageMemoryRequirements device image)
    own <- attempt 5 (dup (Fd (fromIntegral fd)))
    let Fd ownCFd = own
        ownFd = fromIntegral ownCFd
    -- On success the memory owns the descriptor
    unwind (closeFd own) $ do
      properties <-
        attempt 5 (getMemoryFdPropertiesKHR device EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT ownFd)
      type_ <- need 6 (findMemoryType env (requiredTypes requirements .&. importableTypes properties) zero)
      let import_ = ImportMemoryFdInfoKHR EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT ownFd
          dedicated = MemoryDedicatedAllocateInfo image zero
      allocation <-
        attempt 6 (Vk.allocateMemory device (MemoryAllocateInfo (dedicated :& import_ :& ()) (requiredSize requirements) type_) Nothing)
      unwind (Vk.freeMemory device allocation Nothing) $ do
        attempt 7 (Vk.bindImageMemory device image allocation 0)
        let Vk.Image rawImage = image
            DeviceMemory rawMemory = allocation
        pure (Image rawImage rawMemory nullPtr stride madeWidth)

-- | Frees the image. The GPU must be done with it.
destroyImage :: (MonadIO m) => Image -> m ()
destroyImage image = liftIO $ do
  env <- readIORef envRef
  case env of
    Nothing -> pure ()
    Just e -> do
      Vk.destroyImage (envDevice e) (Vk.Image (imageHandle image)) Nothing
      Vk.freeMemory (envDevice e) (DeviceMemory (imageMemory image)) Nothing

-- | Whether this GPU takes a DMA-BUF as an image: a buffer is exported on the
-- device of Godot and imported again. A client which draws with the GPU will hand
-- over buffers which are like it. Left is the reason if it does not, and then the
-- compositor should not offer DMA-BUFs: the clients draw in shared memory.
probeDmabuf :: (MonadIO m) => m (Either Int ())
probeDmabuf = liftIO $ withEnv $ \env -> do
  let device = envDevice env
  image <- attempt 2 (Vk.createImage device (dmabufInfo 64 64) Nothing)
  unwind (destroyRaw env image) $ do
    layout <- attempt 2 (layoutOf env image)
    requirements <- liftIO (Vk.getImageMemoryRequirements device image)
    type_ <- need 3 (findMemoryType env (requiredTypes requirements) zero)
    let export = ExportMemoryAllocateInfo EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT
        dedicated = MemoryDedicatedAllocateInfo image zero
    memory <-
      attempt 3 (Vk.allocateMemory device (MemoryAllocateInfo (dedicated :& export :& ()) (requiredSize requirements) type_) Nothing)
    unwind (Vk.freeMemory device memory Nothing) $ do
      fd <-
        attempt 4 $ do
          Vk.bindImageMemory device image memory 0
          getMemoryFdKHR device (MemoryGetFdInfoKHR memory EXTERNAL_MEMORY_HANDLE_TYPE_DMA_BUF_BIT_EXT)
      imported <- liftIO (runExceptT (importIn env (fromIntegral fd) 64 64 (fromIntegral (layoutPitch layout)) 0))
      liftIO (closeFd (Fd (fromIntegral fd)))
      case imported of
        Left _ -> throwE 4
        Right i -> liftIO (destroyImage i)
