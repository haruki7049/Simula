{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Measures the copy of pixels out of the buffers of clients, which is still C in hswlroots
-- (@cbits/hswlroots.c@), against a version of it written in Haskell. This is a measurement and
-- nothing more: the bindings use the C version. The Haskell version lives here, not in the library.
--
-- Both versions are given the same buffer and the same box, and what they write is compared before
-- anything is timed. Run it with @cabal run hswlroots-copy-bench@.
module Main (main) where

#define _GNU_SOURCE
#define WLR_USE_UNSTABLE
#include <fcntl.h>
#include <linux/dma-buf.h>
#include <linux/udmabuf.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wlr/types/wlr_buffer.h>

import Control.Monad (foldM, forM_, when)
import Data.Bits ((.|.))
import Data.List (sort)
import Data.Word (Word32, Word64, Word8)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes, free, mallocBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peekElemOff, peekByteOff, poke, pokeByteOff, pokeElemOff)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO (hFlush, stdout)
import Text.Printf (printf)
import TestBuffer
import Wlroots.Buffer

type P = Ptr ()

foreign import capi safe "wlr/types/wlr_buffer.h wlr_buffer_begin_data_ptr_access" c_begin :: Ptr Buffer -> Word32 -> Ptr P -> Ptr Word32 -> Ptr CSize -> IO Bool
foreign import capi safe "wlr/types/wlr_buffer.h wlr_buffer_end_data_ptr_access" c_end :: Ptr Buffer -> IO ()
foreign import capi unsafe "sys/mman.h mmap" c_mmap :: P -> CSize -> CInt -> CInt -> CInt -> CInt -> IO P
foreign import capi unsafe "sys/mman.h munmap" c_munmap :: P -> CSize -> IO CInt
foreign import capi unsafe "sys/ioctl.h ioctl" c_ioctlSync :: CInt -> CInt -> Ptr Word64 -> IO CInt
foreign import capi unsafe "sys/ioctl.h ioctl" c_ioctlCreate :: CInt -> CInt -> P -> IO CInt
foreign import capi unsafe "sys/mman.h memfd_create" c_memfdCreate :: CString -> CInt -> IO CInt
foreign import capi unsafe "unistd.h ftruncate" c_ftruncate :: CInt -> CInt -> IO CInt
foreign import capi unsafe "fcntl.h open" c_open :: CString -> CInt -> IO CInt
foreign import capi unsafe "fcntl.h fcntl" c_fcntlSeal :: CInt -> CInt -> CInt -> IO CInt

argb8888, xrgb8888 :: Word32
argb8888 = 0x34325241
xrgb8888 = 0x34325258

-- The Haskell version ----------------------------------------------------------------------------

-- | The same as @hswlr_copy_box@: a box of ARGB8888 or XRGB8888 pixels to the same place in the
-- destination, clipped to the source; a format without alpha comes out opaque. 0 or the number of
-- the reason (3: the format, 4: no memory), as in the C version.
copyBox :: Ptr Word8 -> Int -> Word32 -> Int -> Int -> Ptr Word8 -> Int -> Int -> Int -> Int -> Int -> IO CInt
copyBox source stride format sourceWidth sourceHeight destination destinationStride x0 y0 width0 height0
  | format /= argb8888 && format /= xrgb8888 = pure 3
  | otherwise = do
      let (x, width1) = if x0 < 0 then (0, width0 + x0) else (x0, width0)
          (y, height1) = if y0 < 0 then (0, height0 + y0) else (y0, height0)
          width = if x + width1 > sourceWidth then sourceWidth - x else width1
          height = if y + height1 > sourceHeight then sourceHeight - y else height1
      if format == argb8888
        then do
          forM_' y (y + height) $ \row ->
            copyBytes (destination `plusPtr` (row * destinationStride + x * 4)) (source `plusPtr` (row * stride + x * 4)) (width * 4)
          pure 0
        else
          if width <= 0
            then pure 0
            else do
              -- A row is read by memcpy in wide loads into a buffer in the cache, and made opaque there
              rowBuffer <- mallocBytes (width * 4) :: IO (Ptr Word32)
              forM_' y (y + height) $ \row -> do
                copyBytes rowBuffer (castPtr (source `plusPtr` (row * stride + x * 4))) (width * 4)
                let target = castPtr (destination `plusPtr` (row * destinationStride + x * 4)) :: Ptr Word32
                    -- Two pixels at a time, in 64-bit words (GHC does not vectorize), and the last one alone
                    pairs = width `div` 2
                    goPairs !i = when (i < pairs) $ do
                      two <- peekElemOff (castPtr rowBuffer :: Ptr Word64) i
                      pokeElemOff (castPtr target :: Ptr Word64) i (two .|. 0xff000000ff000000)
                      goPairs (i + 1)
                goPairs (0 :: Int)
                when (odd width) $ do
                  pixel <- peekElemOff rowBuffer (width - 1)
                  pokeElemOff target (width - 1) (pixel .|. 0xff000000)
              free rowBuffer
              pure 0

forM_' :: Int -> Int -> (Int -> IO ()) -> IO ()
forM_' from to action = go from
  where
    go !i = when (i < to) $ action i >> go (i + 1)

-- | A box of the pixels of a buffer, through its data access, as @hswlr_buffer_copy_bgra@ does.
bufferCopy :: Ptr Buffer -> Int -> Int -> Ptr Word8 -> Int -> (Int, Int, Int, Int) -> IO CInt
bufferCopy buffer width height destination destinationStride (x, y, w, h) =
  allocaBytes 24 $ \area -> do
    let dataOut = area :: Ptr P
        formatOut = castPtr (area `plusPtr` 8) :: Ptr Word32
        strideOut = castPtr (area `plusPtr` 16) :: Ptr CSize
    ok <- c_begin buffer #{const WLR_BUFFER_DATA_PTR_ACCESS_READ} dataOut formatOut strideOut
    if not ok
      then pure 1
      else do
        source <- peekElemOff dataOut 0
        format <- peekElemOff formatOut 0
        stride <- peekElemOff strideOut 0
        result <- copyBox (castPtr source) (fromIntegral stride) format width height destination destinationStride x y w h
        c_end buffer
        pure result

-- | A box of the pixels of a DMA-BUF, by mapping it, as @hswlr_dmabuf_copy_bgra@ does.
dmabufCopy :: Dmabuf -> Ptr Word8 -> Int -> (Int, Int, Int, Int) -> IO CInt
dmabufCopy attributes destination destinationStride (x, y, w, h) = case dmabufPlanes attributes of
  [Plane fd offset stride] -> do
    let len = offset + stride * dmabufHeight attributes
    mapped <- c_mmap nullPtr (fromIntegral len) #{const PROT_READ} #{const MAP_SHARED} (fromIntegral fd) 0
    if mapped == nullPtr `plusPtr` (-1)
      then pure 2
      else do
        let sync flags = allocaBytes 8 $ \area -> poke (castPtr area :: Ptr Word64) flags >> () <$ c_ioctlSync (fromIntegral fd) #{const DMA_BUF_IOCTL_SYNC} area
        sync (#{const DMA_BUF_SYNC_START} .|. #{const DMA_BUF_SYNC_READ})
        result <- copyBox (castPtr (mapped `plusPtr` offset)) stride (dmabufFormat attributes) (dmabufWidth attributes) (dmabufHeight attributes) destination destinationStride x y w h
        sync (#{const DMA_BUF_SYNC_END} .|. #{const DMA_BUF_SYNC_READ})
        _ <- c_munmap mapped (fromIntegral len)
        pure result
  _ -> pure 5

-- Sources ---------------------------------------------------------------------------------------------

pixelOf :: Int -> Int -> Word32
pixelOf x y = fromIntegral (x * 7 + y * 13 + 1) * 0x01010101

fill :: Ptr Word32 -> Int -> Int -> Int -> IO ()
fill pixels width height strideWords =
  forM_ [0 .. height - 1] $ \y -> forM_ [0 .. width - 1] $ \x -> pokeElemOff pixels (y * strideWords + x) (pixelOf x y)

-- | A file of memory with the pixels in it
memoryFd :: Int -> Int -> Bool -> IO CInt
memoryFd width height sealable = do
  let size = width * height * 4
  fd <- withCString "bench" $ \name -> c_memfdCreate name (if sealable then #{const MFD_ALLOW_SEALING} else 0)
  _ <- c_ftruncate fd (fromIntegral size)
  mapped <- c_mmap nullPtr (fromIntegral size) (#{const PROT_READ} .|. #{const PROT_WRITE}) #{const MAP_SHARED} fd 0
  fill (castPtr mapped) width height width
  _ <- c_munmap mapped (fromIntegral size)
  pure fd

-- | A real DMA-BUF, which the kernel makes of a file of memory (udmabuf): its memory is ordinary
-- memory, not that of a GPU.
udmabufFd :: Int -> Int -> IO (Maybe CInt)
udmabufFd width height = do
  memory <- memoryFd width height True
  _ <- c_fcntlSeal memory #{const F_ADD_SEALS} #{const F_SEAL_SHRINK}
  device <- withCString "/dev/udmabuf" $ \path -> c_open path #{const O_RDWR}
  if device < 0
    then pure Nothing
    else allocaBytes 24 $ \request -> do
      pokeByteOff request 0 (fromIntegral memory :: Word32)
      pokeByteOff request 4 (0 :: Word32)
      pokeByteOff request 8 (0 :: Word64)
      pokeByteOff request 16 (fromIntegral (width * height * 4) :: Word64)
      made <- c_ioctlCreate device #{const UDMABUF_CREATE} request
      pure (if made < 0 then Nothing else Just made)

status :: Either CopyFailure () -> CInt
status = either (const 1) (const 0)

-- Timing -----------------------------------------------------------------------------------------------

-- | Runs the action until about a third of a second has passed (at least 15 times), and gives the
-- median and the minimum of the times in nanoseconds.
timeIt :: IO () -> IO (Double, Double)
timeIt action = do
  forM_ [1 .. 3 :: Int] (const action)
  let sample = do
        start <- getMonotonicTimeNSec
        action
        end <- getMonotonicTimeNSec
        pure (fromIntegral (end - start) :: Double)
      go acc total
        | (total > 3.0e8 && length acc >= 15) || length acc >= 3000 = pure acc
        | otherwise = sample >>= \t -> go (t : acc) (total + t)
  times <- sort <$> go [] 0
  pure (times !! (length times `div` 2), minimum times)

main :: IO ()
main = do
  printf "%-14s %-9s %-26s %12s %12s %12s %12s %7s\n" "source" "format" "box (of 1920x1080|3840x2160)" "C median" "C min" "Haskell med" "Haskell min" "H/C"
  forM_ [(1920, 1080, [(0, 0, 1920, 1080), (100, 100, 256, 256)]), (3840, 2160, [(0, 0, 3840, 2160)])] $ \(width, height, boxes) ->
    forM_ [argb8888, xrgb8888] $ \format -> do
      let strideBytes = width * 4
      -- Three kinds of source: memory behind the data access of a buffer (which is what a buffer of
      -- shared memory is), a file of memory read as a DMA-BUF, and a real DMA-BUF
      buffer <- testBufferCreate width height format
      forM_ [0 .. height - 1] $ \y -> forM_ [0 .. width - 1] $ \x -> testBufferSet buffer x y (pixelOf x y)
      plain <- memoryFd width height False
      real <- udmabufFd width height
      let dmabuf fd = Dmabuf width height format 0 [Plane (fromIntegral fd) 0 strideBytes]
          sources =
            [ ("shm", \box dst -> (bufferTryCopyBgra buffer dst strideBytes (toBox box) >>= pure . status, bufferCopy buffer width height dst strideBytes box)),
              ("dmabuf-memfd", \box dst -> (dmabufTryCopyBgra (dmabuf plain) dst strideBytes (toBox box) >>= pure . status, dmabufCopy (dmabuf plain) dst strideBytes box))
            ]
              ++ [("dmabuf-udmabuf", \box dst -> (dmabufTryCopyBgra (dmabuf fd) dst strideBytes (toBox box) >>= pure . status, dmabufCopy (dmabuf fd) dst strideBytes box)) | Just fd <- [real]]
      forM_ boxes $ \box -> forM_ sources $ \(name, make) -> do
        let size = strideBytes * height
        destinationC <- mallocBytes size
        destinationH <- mallocBytes size
        forM_ [0 .. size - 1] $ \i -> pokeByteOff destinationC i (0 :: Word8) >> pokeByteOff destinationH i (0 :: Word8)
        let (viaC, viaHaskell) = (fst (make box destinationC), snd (make box destinationH))
        rc <- viaC
        rh <- viaHaskell
        same <- foldM (\ok i -> if not ok then pure False else (==) <$> (peekByteOff destinationC i :: IO Word8) <*> peekByteOff destinationH i) True [0 .. size - 1]
        when (rc /= 0 || rh /= 0 || not same) $ printf "MISMATCH %s %s: C=%d Haskell=%d same=%s\n" name (show format) (fromIntegral rc :: Int) (fromIntegral rh :: Int) (show same)
        (cMedian, cMin) <- timeIt (() <$ viaC)
        (hMedian, hMin) <- timeIt (() <$ viaHaskell)
        let (bx, by, bw, bh) = box
        printf "%-14s %-9s %-26s %12.0f %12.0f %12.0f %12.0f %7.2f\n" name (if format == argb8888 then "ARGB8888" else "XRGB8888") (show (bw, bh) ++ " at " ++ show (bx, by) ++ " of " ++ show width ++ "x" ++ show height) cMedian cMin hMedian hMin (hMedian / cMedian)
        hFlush stdout
        free destinationC
        free destinationH
  where
    toBox (x, y, w, h) = Box x y w h
