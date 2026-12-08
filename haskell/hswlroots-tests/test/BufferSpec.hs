module BufferSpec (spec) where

import Control.Monad (forM_)
import Data.Bits (shiftR, (.&.))
import Data.List (isInfixOf)
import Data.Word (Word32, Word8)
import Foreign.Marshal.Array (allocaArray, peekArray, pokeArray)
import Foreign.Ptr (Ptr, plusPtr)
import System.Posix.IO (closeFd, createPipe)
import Test.Hspec
import Wlroots.Buffer

foreign import ccall unsafe "test_buffer_create"
  testBufferCreate :: Int -> Int -> Word32 -> IO (Ptr Buffer)

foreign import ccall unsafe "test_buffer_set"
  testBufferSet :: Ptr Buffer -> Int -> Int -> Word32 -> IO ()

foreign import ccall unsafe "test_buffer_free"
  testBufferFree :: Ptr Buffer -> IO ()

foreign import ccall unsafe "test_buffer_create_unreadable"
  testBufferCreateUnreadable :: Int -> Int -> IO (Ptr Buffer)

foreign import ccall unsafe "test_buffer_free_unreadable"
  testBufferFreeUnreadable :: Ptr Buffer -> IO ()

foreign import ccall unsafe "test_buffer_destroyed_count"
  testBufferDestroyedCount :: IO Int

foreign import ccall unsafe "test_memfd_create"
  testMemfdCreate :: Int -> IO Int

foreign import ccall unsafe "test_memfd_set"
  testMemfdSet :: Int -> Int -> Word32 -> IO ()

-- | The FourCC codes of the formats
argb8888, xrgb8888 :: Word32
argb8888 = 0x34325241
xrgb8888 = 0x34325258

-- | A pixel whose four bytes are all the same, and tell where it is.
pixelAt :: Int -> Int -> Word32
pixelAt x y = (0x40 + fromIntegral (y * 16 + x)) * 0x01010101

-- | The bytes of a pixel in little-endian order: B, G, R, A.
bytesOf :: Word32 -> [Word8]
bytesOf pixel = [fromIntegral ((pixel `shiftR` shift) .&. 0xff) | shift <- [0, 8, 16, 24]]

-- | A buffer of 4 by 3 pixels, with the pixel at every place.
withBuffer :: Word32 -> (Int -> Int -> Word32) -> (Ptr Buffer -> IO a) -> IO a
withBuffer format pixel action = do
  buffer <- testBufferCreate 4 3 format
  forM_ [0 .. 2] $ \y -> forM_ [0 .. 3] $ \x -> testBufferSet buffer x y (pixel x y)
  result <- action buffer
  testBufferFree buffer
  pure result

-- | Copies the box into a destination of zeros, with rows of 20 bytes, and
-- tells whether it worked and what the rows hold afterwards.
copyBox :: Ptr Buffer -> Box -> IO (Bool, [[Word8]])
copyBox buffer box =
  allocaArray (stride * 3) $ \destination -> do
    pokeArray destination (replicate (stride * 3) 0)
    copied <- bufferCopyBgra buffer destination stride box
    rows <- mapM (\index -> peekArray stride (destination `plusPtr` (index * stride))) [0 .. 2]
    pure (copied, rows)
  where
    stride = 20

-- | A row of 20 bytes: the pixels, then the padding of 4 bytes.
row :: [Word32] -> [Word8]
row pixels = concatMap bytesOf pixels ++ replicate 4 0

spec :: Spec
spec = do
  bufferSpec
  dmabufSpec
  copyFailureSpec

bufferSpec :: Spec
bufferSpec = describe "Wlroots.Buffer" $ do
  it "has nothing to say about a buffer which is not a DMA-BUF" $
    withBuffer argb8888 pixelAt $ \buffer ->
      bufferDmabuf buffer `shouldReturn` Nothing

  it "keeps a locked buffer alive until it is unlocked" $ do
    destroyedBefore <- testBufferDestroyedCount
    buffer <- testBufferCreate 4 3 argb8888
    bufferLock buffer
    -- The producer lets go of it, but the lock holds it
    testBufferFree buffer
    testBufferDestroyedCount `shouldReturn` destroyedBefore
    bufferUnlock buffer
    testBufferDestroyedCount `shouldReturn` (destroyedBefore + 1)

  it "tells the size of a buffer" $
    withBuffer argb8888 pixelAt $ \buffer ->
      bufferSize buffer `shouldReturn` (4, 3)

  it "copies every byte of an ARGB8888 buffer, and leaves the padding alone" $
    withBuffer argb8888 pixelAt $ \buffer -> do
      result <- copyBox buffer (Box 0 0 4 3)
      result `shouldBe` (True, [row [pixelAt x y | x <- [0 .. 3]] | y <- [0 .. 2]])

  it "makes the pixels of an XRGB8888 buffer opaque" $
    withBuffer xrgb8888 (\x y -> pixelAt x y .&. 0x00ffffff) $ \buffer -> do
      result <- copyBox buffer (Box 0 0 4 3)
      result
        `shouldBe` (True, [row [pixelAt x y .&. 0x00ffffff + 0xff000000 | x <- [0 .. 3]] | y <- [0 .. 2]])

  it "copies only the box, to the same place" $
    withBuffer argb8888 pixelAt $ \buffer -> do
      result <- copyBox buffer (Box 1 1 2 1)
      result
        `shouldBe` ( True,
                     [ row [0, 0, 0, 0],
                       row [0, pixelAt 1 1, pixelAt 2 1, 0],
                       row [0, 0, 0, 0]
                     ]
                   )

  it "clips a box which reaches out of the buffer" $
    withBuffer argb8888 pixelAt $ \buffer -> do
      result <- copyBox buffer (Box 2 1 10 10)
      result
        `shouldBe` ( True,
                     [ row [0, 0, 0, 0],
                       row [0, 0, pixelAt 2 1, pixelAt 3 1],
                       row [0, 0, pixelAt 2 2, pixelAt 3 2]
                     ]
                   )

  it "refuses a format it does not know" $
    withBuffer 0x12345678 (\_ _ -> 0) $ \buffer -> do
      (copied, _) <- copyBox buffer (Box 0 0 4 3)
      copied `shouldBe` False

  it "says why a buffer could not be copied: a format it does not know" $
    withBuffer 0x12345678 (\_ _ -> 0) $ \buffer ->
      withDestination $ \destination ->
        bufferTryCopyBgra buffer destination 20 (Box 0 0 4 3) `shouldReturn` Left CopyUnknownFormat

  it "says why a buffer could not be copied: it is not memory" $ do
    buffer <- testBufferCreateUnreadable 4 3
    result <- withDestination $ \destination -> bufferTryCopyBgra buffer destination 20 (Box 0 0 4 3)
    testBufferFreeUnreadable buffer
    result `shouldBe` Left CopyUnreadable

  it "says that a buffer which was copied was" $
    withBuffer argb8888 pixelAt $ \buffer ->
      withDestination $ \destination ->
        bufferTryCopyBgra buffer destination 20 (Box 0 0 4 3) `shouldReturn` Right ()

-- | A DMA-BUF which is plain memory: 4 by 3 pixels, with the stride and the
-- offset given, holding the pixel at every place.
withMemory :: Word32 -> Int -> Int -> (Word32 -> Int -> Int -> Int -> Dmabuf) -> (Dmabuf -> IO a) -> IO a
withMemory format stride offset make action = do
  fd <- testMemfdCreate (offset + stride * 3)
  forM_ [0 .. 2] $ \y -> forM_ [0 .. 3] $ \x ->
    testMemfdSet fd (offset + y * stride + x * 4) (pixelAt x y .&. (if format == xrgb8888 then 0x00ffffff else 0xffffffff))
  action (make format fd stride offset)

memoryDmabuf :: Word32 -> Int -> Int -> Int -> Dmabuf
memoryDmabuf format fd stride offset =
  Dmabuf 4 3 format 0 [Plane fd offset stride]

copyDmabufBox :: Dmabuf -> Box -> IO (Bool, [[Word8]])
copyDmabufBox attributes box =
  allocaArray (20 * 3) $ \destination -> do
    pokeArray destination (replicate (20 * 3) (0 :: Word8))
    copied <- dmabufCopyBgra attributes destination 20 box
    rows <- mapM (\index -> peekArray 20 (destination `plusPtr` (index * 20))) [0 .. 2]
    pure (copied, rows)

-- | A destination of zeros which is large enough for the copies of these tests.
withDestination :: (Ptr Word8 -> IO a) -> IO a
withDestination action = allocaArray (20 * 3) $ \destination -> do
  pokeArray destination (replicate (20 * 3) 0)
  action destination

dmabufSpec :: Spec
dmabufSpec = describe "a DMA-BUF read through its descriptor" $ do
  it "copies the pixels of an ARGB8888 buffer, whose rows are padded" $
    withMemory argb8888 32 0 memoryDmabuf $ \attributes -> do
      result <- copyDmabufBox attributes (Box 0 0 4 3)
      result `shouldBe` (True, [row [pixelAt x y | x <- [0 .. 3]] | y <- [0 .. 2]])

  it "starts at the offset of the plane, and copies only the box" $
    withMemory argb8888 32 8 memoryDmabuf $ \attributes -> do
      result <- copyDmabufBox attributes (Box 1 1 2 1)
      result
        `shouldBe` ( True,
                     [ row [0, 0, 0, 0],
                       row [0, pixelAt 1 1, pixelAt 2 1, 0],
                       row [0, 0, 0, 0]
                     ]
                   )

  it "makes the pixels of an XRGB8888 buffer opaque" $
    withMemory xrgb8888 32 0 memoryDmabuf $ \attributes -> do
      result <- copyDmabufBox attributes (Box 0 0 4 3)
      result
        `shouldBe` (True, [row [pixelAt x y .&. 0x00ffffff + 0xff000000 | x <- [0 .. 3]] | y <- [0 .. 2]])

  it "refuses a format it does not know" $
    withMemory argb8888 32 0 (\_ fd s o -> memoryDmabuf 0x12345678 fd s o) $ \attributes -> do
      (copied, _) <- copyDmabufBox attributes (Box 0 0 4 3)
      copied `shouldBe` False

  it "says why a DMA-BUF could not be copied: a format it does not know" $
    withMemory argb8888 32 0 (\_ fd s o -> memoryDmabuf 0x12345678 fd s o) $ \attributes ->
      withDestination $ \destination ->
        dmabufTryCopyBgra attributes destination 20 (Box 0 0 4 3) `shouldReturn` Left CopyUnknownFormat

  it "says why a DMA-BUF could not be copied: its descriptor cannot be mapped" $ do
    -- The end of a pipe is not memory
    (readEnd, writeEnd) <- createPipe
    let attributes = memoryDmabuf argb8888 (fromIntegral readEnd) 32 0
    result <- withDestination $ \destination -> dmabufTryCopyBgra attributes destination 20 (Box 0 0 4 3)
    closeFd readEnd
    closeFd writeEnd
    case result of
      Left (CopyCannotMap number) -> number `shouldSatisfy` (> 0)
      other -> expectationFailure ("expected a failure to map, got " ++ show other)

  it "says why a DMA-BUF could not be copied: it has not one plane" $ do
    let none = Dmabuf 4 3 argb8888 0 []
        two = Dmabuf 4 3 argb8888 0 [Plane 0 0 32, Plane 1 0 32]
    withDestination $ \destination -> do
      dmabufTryCopyBgra none destination 20 (Box 0 0 4 3) `shouldReturn` Left (CopyPlanes 0)
      dmabufTryCopyBgra two destination 20 (Box 0 0 4 3) `shouldReturn` Left (CopyPlanes 2)

  it "says that a DMA-BUF which was copied was" $
    withMemory argb8888 32 0 memoryDmabuf $ \attributes ->
      withDestination $ \destination ->
        dmabufTryCopyBgra attributes destination 20 (Box 0 0 4 3) `shouldReturn` Right ()

  it "counts a descriptor which cannot say as done" $
    withMemory argb8888 32 0 memoryDmabuf $ \attributes ->
      dmabufReady attributes `shouldReturn` True

copyFailureSpec :: Spec
copyFailureSpec = describe "describeCopyFailure" $ do
  it "says something for every reason" $
    forM_ [CopyUnreadable, CopyCannotMap 1, CopyUnknownFormat, CopyOutOfMemory, CopyPlanes 2, CopyUnknown 9] $ \reason ->
      describeCopyFailure reason `shouldSatisfy` (not . null)
  it "says what errno was, when the memory cannot be mapped" $
    describeCopyFailure (CopyCannotMap 1) `shouldSatisfy` isInfixOf "Operation not permitted"
  it "says how many planes there are" $
    describeCopyFailure (CopyPlanes 2) `shouldSatisfy` isInfixOf "2 planes"
