{-# LANGUAGE CApiFFI #-}

-- | Buffers in plain memory, to test what reads buffers, and files of memory to test what
-- reads a DMA-BUF through its descriptor. The implementation of the buffers is written
-- here: wlroots calls it back, from @wlr_buffer_drop@, which is why that call is @safe@.
module TestBuffer
  ( testBufferCreate,
    testBufferSet,
    testBufferFree,
    testBufferCreateUnreadable,
    testBufferFreeUnreadable,
    testBufferDestroyedCount,
    testMemfdCreate,
    testMemfdSet,
  )
where

#define _GNU_SOURCE
#define WLR_USE_UNSTABLE
#include <stdint.h>
#include <stdlib.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wlr/interfaces/wlr_buffer.h>
#include <wlr/types/wlr_buffer.h>

import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Word (Word32)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (callocBytes, free)
import Foreign.Ptr (FunPtr, Ptr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff)
import System.IO.Unsafe (unsafePerformIO)
import Wlroots.Buffer (Buffer)

foreign import capi unsafe "wlr/interfaces/wlr_buffer.h wlr_buffer_init"
  c_bufferInit :: Ptr Buffer -> Ptr () -> CInt -> CInt -> IO ()

-- Safe: the drop destroys the buffer, which calls back into the implementation here.
foreign import capi safe "wlr/types/wlr_buffer.h wlr_buffer_drop"
  c_bufferDrop :: Ptr Buffer -> IO ()

foreign import capi unsafe "sys/mman.h memfd_create"
  c_memfdCreate :: CString -> CInt -> IO CInt

foreign import capi unsafe "unistd.h ftruncate"
  c_ftruncate :: CInt -> CInt -> IO CInt

foreign import capi unsafe "unistd.h close"
  c_close :: CInt -> IO CInt

foreign import capi unsafe "sys/mman.h mmap"
  c_mmap :: Ptr () -> CSize -> CInt -> CInt -> CInt -> CInt -> IO (Ptr Word32)

foreign import capi unsafe "sys/mman.h munmap"
  c_munmap :: Ptr Word32 -> CSize -> IO CInt

type Destroy = Ptr Buffer -> IO ()

type Begin = Ptr Buffer -> Word32 -> Ptr (Ptr ()) -> Ptr Word32 -> Ptr CSize -> IO Bool

type End = Ptr Buffer -> IO ()

foreign import ccall "wrapper" wrapDestroy :: Destroy -> IO (FunPtr Destroy)

foreign import ccall "wrapper" wrapBegin :: Begin -> IO (FunPtr Begin)

foreign import ccall "wrapper" wrapEnd :: End -> IO (FunPtr End)

-- The block of a buffer is the @wlr_buffer@, then the pixels, then the format
baseSize :: Int
baseSize = #{size struct wlr_buffer}

pixelsOffset, formatOffset :: Int
pixelsOffset = baseSize
formatOffset = baseSize + 8

{-# NOINLINE destroyed #-}
destroyed :: IORef Int
destroyed = unsafePerformIO (newIORef 0)

-- | The implementations are the same for every buffer, so they are made once and never freed.
{-# NOINLINE readableImpl #-}
readableImpl :: Ptr ()
readableImpl = unsafePerformIO $ do
  table <- callocBytes #{size struct wlr_buffer_impl}
  destroy <- wrapDestroy $ \buffer -> do
    atomicModifyIORef' destroyed (\n -> (n + 1, ()))
    peekByteOff buffer pixelsOffset >>= (free :: Ptr Word32 -> IO ())
    free buffer
  begin <- wrapBegin $ \buffer _ dataOut formatOut strideOut -> do
    pixels <- peekByteOff buffer pixelsOffset :: IO (Ptr Word32)
    format <- peekByteOff buffer formatOffset :: IO Word32
    width <- peekByteOff buffer #{offset struct wlr_buffer, width} :: IO CInt
    pokeByteOff dataOut 0 pixels
    pokeByteOff formatOut 0 format
    pokeByteOff strideOut 0 (fromIntegral width * 4 :: CSize)
    pure True
  end <- wrapEnd (\_ -> pure ())
  pokeByteOff table #{offset struct wlr_buffer_impl, destroy} destroy
  pokeByteOff table #{offset struct wlr_buffer_impl, begin_data_ptr_access} begin
  pokeByteOff table #{offset struct wlr_buffer_impl, end_data_ptr_access} end
  pure table

-- | A buffer which cannot be read as memory, like one of a GPU which is not a DMA-BUF either.
{-# NOINLINE unreadableImpl #-}
unreadableImpl :: Ptr ()
unreadableImpl = unsafePerformIO $ do
  table <- callocBytes #{size struct wlr_buffer_impl}
  destroy <- wrapDestroy free
  pokeByteOff table #{offset struct wlr_buffer_impl, destroy} destroy
  pure table

testBufferCreate :: Int -> Int -> Word32 -> IO (Ptr Buffer)
testBufferCreate width height format = do
  block <- callocBytes (baseSize + 16)
  pixels <- callocBytes (width * height * 4) :: IO (Ptr Word32)
  pokeByteOff block pixelsOffset pixels
  pokeByteOff block formatOffset format
  c_bufferInit block readableImpl (fromIntegral width) (fromIntegral height)
  pure block

testBufferCreateUnreadable :: Int -> Int -> IO (Ptr Buffer)
testBufferCreateUnreadable width height = do
  block <- callocBytes baseSize
  c_bufferInit block unreadableImpl (fromIntegral width) (fromIntegral height)
  pure block

testBufferSet :: Ptr Buffer -> Int -> Int -> Word32 -> IO ()
testBufferSet buffer x y pixel = do
  pixels <- peekByteOff buffer pixelsOffset :: IO (Ptr Word32)
  width <- peekByteOff buffer #{offset struct wlr_buffer, width} :: IO CInt
  pokeByteOff pixels ((y * fromIntegral width + x) * 4) pixel

testBufferFree, testBufferFreeUnreadable :: Ptr Buffer -> IO ()
testBufferFree = c_bufferDrop
testBufferFreeUnreadable = c_bufferDrop

testBufferDestroyedCount :: IO Int
testBufferDestroyedCount = readIORef destroyed

-- | A file descriptor of memory, for what reads a DMA-BUF through its descriptor.
testMemfdCreate :: Int -> IO Int
testMemfdCreate size = do
  fd <- withCString "test" $ \name -> c_memfdCreate name 0
  if fd < 0
    then pure (fromIntegral fd)
    else do
      cut <- c_ftruncate fd (fromIntegral size)
      if cut /= 0 then c_close fd >> pure (-1) else pure (fromIntegral fd)

testMemfdSet :: Int -> Int -> Word32 -> IO ()
testMemfdSet fd offset value = do
  let length' = fromIntegral (offset + 4)
  -- PROT_READ | PROT_WRITE, MAP_SHARED
  mapped <- c_mmap nullPtr length' 3 1 (fromIntegral fd) 0
  when (mapped /= nullPtr `plusPtr` (-1)) $ do
    pokeByteOff mapped offset value
    _ <- c_munmap mapped length'
    pure ()
