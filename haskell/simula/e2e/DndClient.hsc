{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | A client for the end-to-end tests of drag and drop. Its window is the source of a drag and its
-- target at once: a press of the left button starts a drag of a text (with an icon, if asked for
-- by the first argument, "icon"), and the drop on its own window is read. With the first argument
-- "away", the window takes no input any more once the drag has entered it, so that the pointer is over
-- no window while the drag goes on. What happens is said on the standard output, one line each, which
-- the test looks for:
--
-- > READY            the window is up and the seat has a pointer
-- > STARTED          a press started a drag
-- > ENTERED          the drag entered the window
-- > LEFT             the drag left the window without a drop
-- > DROPPED <text>   the text which was dropped on the window
-- > FINISHED         the source was told that the drop was done
-- > CANCELLED        the source was told that the drag was cancelled
--
-- It is built by the test (see e2e/Main.hs) with hsc2hs, ghc, wayland-scanner and the protocols of
-- wayland-protocols; nothing else uses it.
module Main (main) where

#define _GNU_SOURCE
#include <fcntl.h>
#include <linux/input-event-codes.h>
#include <poll.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wayland-client.h>
#include "xdg-shell-client-protocol.h"

import Control.Exception (SomeException, try)
import Control.Monad (forM_, unless, when)
import Data.IORef
    ( IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef )
import Data.Int (Int16, Int32)
import Data.Word (Word32, Word8)
import Foreign.C.Error (Errno (..), eINTR, getErrno)
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes, callocBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (FunPtr, Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff, pokeByteOff, pokeElemOff)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, hPutStrLn, stderr, stdout)
import System.IO.Unsafe (unsafePerformIO)

type P = Ptr ()

-- libwayland ----------------------------------------------------------------------------------

foreign import capi unsafe "wayland-client.h wl_display_connect" c_connect :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_display_get_registry" c_getRegistry :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_registry_add_listener" c_registryAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_registry_bind" c_registryBind :: P -> Word32 -> P -> Word32 -> IO P
foreign import capi unsafe "wayland-client.h wl_display_flush" c_flush :: P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_display_prepare_read" c_prepareRead :: P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_display_get_fd" c_getFd :: P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_display_read_events" c_readEvents :: P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_display_cancel_read" c_cancelRead :: P -> IO ()
-- Safe: they run the listeners, which are Haskell.
foreign import capi safe "wayland-client.h wl_display_roundtrip" c_roundtrip :: P -> IO CInt
foreign import capi safe "wayland-client.h wl_display_dispatch_pending" c_dispatchPending :: P -> IO CInt
foreign import capi safe "poll.h poll" c_poll :: P -> CSize -> CInt -> IO CInt

foreign import capi unsafe "wayland-client.h wl_compositor_create_surface" c_createSurface :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_compositor_create_region" c_createRegion :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_region_destroy" c_regionDestroy :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_surface_set_input_region" c_surfaceSetInputRegion :: P -> P -> IO ()
foreign import capi unsafe "wayland-client.h wl_surface_attach" c_surfaceAttach :: P -> P -> Int32 -> Int32 -> IO ()
foreign import capi unsafe "wayland-client.h wl_surface_commit" c_surfaceCommit :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_shm_create_pool" c_shmCreatePool :: P -> CInt -> Int32 -> IO P
foreign import capi unsafe "wayland-client.h wl_shm_pool_create_buffer" c_poolCreateBuffer :: P -> Int32 -> Int32 -> Int32 -> Int32 -> Word32 -> IO P
foreign import capi unsafe "wayland-client.h wl_shm_pool_destroy" c_poolDestroy :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_seat_add_listener" c_seatAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_seat_get_pointer" c_seatGetPointer :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_pointer_add_listener" c_pointerAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_data_device_manager_create_data_source" c_createDataSource :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_data_device_manager_get_data_device" c_getDataDevice :: P -> P -> IO P
foreign import capi unsafe "wayland-client.h wl_data_source_offer" c_sourceOffer :: P -> CString -> IO ()
foreign import capi unsafe "wayland-client.h wl_data_source_add_listener" c_sourceAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_data_source_set_actions" c_sourceSetActions :: P -> Word32 -> IO ()
foreign import capi unsafe "wayland-client.h wl_data_source_destroy" c_sourceDestroy :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_data_device_add_listener" c_deviceAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_data_device_start_drag" c_startDrag :: P -> P -> P -> P -> Word32 -> IO ()
foreign import capi unsafe "wayland-client.h wl_data_offer_add_listener" c_offerAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_data_offer_accept" c_offerAccept :: P -> Word32 -> CString -> IO ()
foreign import capi unsafe "wayland-client.h wl_data_offer_set_actions" c_offerSetActions :: P -> Word32 -> Word32 -> IO ()
foreign import capi unsafe "wayland-client.h wl_data_offer_receive" c_offerReceive :: P -> CString -> CInt -> IO ()
foreign import capi unsafe "wayland-client.h wl_data_offer_finish" c_offerFinish :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_data_offer_destroy" c_offerDestroy :: P -> IO ()

foreign import capi unsafe "xdg-shell-client-protocol.h xdg_wm_base_add_listener" c_wmBaseAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_wm_base_pong" c_wmBasePong :: P -> Word32 -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_wm_base_get_xdg_surface" c_getXdgSurface :: P -> P -> IO P
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_surface_add_listener" c_xdgSurfaceAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_surface_ack_configure" c_ackConfigure :: P -> Word32 -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_surface_get_toplevel" c_getToplevel :: P -> IO P
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_toplevel_add_listener" c_toplevelAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_toplevel_set_title" c_setTitle :: P -> CString -> IO ()

foreign import capi unsafe "sys/mman.h memfd_create" c_memfdCreate :: CString -> CInt -> IO CInt
foreign import capi unsafe "unistd.h ftruncate" c_ftruncate :: CInt -> CInt -> IO CInt
foreign import capi unsafe "sys/mman.h mmap" c_mmap :: P -> CSize -> CInt -> CInt -> CInt -> CInt -> IO P
foreign import capi unsafe "unistd.h close" c_close :: CInt -> IO CInt
foreign import capi unsafe "unistd.h write" c_write :: CInt -> CString -> CSize -> IO Int
foreign import capi unsafe "unistd.h read" c_read :: CInt -> P -> CSize -> IO Int
foreign import capi unsafe "unistd.h pipe2" c_pipe2 :: Ptr CInt -> CInt -> IO CInt

foreign import ccall unsafe "&wl_compositor_interface" compositorInterface :: P
foreign import ccall unsafe "&wl_shm_interface" shmInterface :: P
foreign import ccall unsafe "&wl_seat_interface" seatInterface :: P
foreign import ccall unsafe "&wl_data_device_manager_interface" managerInterface :: P
foreign import ccall unsafe "&xdg_wm_base_interface" wmBaseInterface :: P

-- The state ------------------------------------------------------------------------------------

compositor, shm, wmBase, seat, manager, device, surface, incoming, windowBuffer :: IORef P
compositor = unsafePerformIO (newIORef nullPtr)
shm = unsafePerformIO (newIORef nullPtr)
wmBase = unsafePerformIO (newIORef nullPtr)
seat = unsafePerformIO (newIORef nullPtr)
manager = unsafePerformIO (newIORef nullPtr)
device = unsafePerformIO (newIORef nullPtr)
surface = unsafePerformIO (newIORef nullPtr)
incoming = unsafePerformIO (newIORef nullPtr)
windowBuffer = unsafePerformIO (newIORef nullPtr)
{-# NOINLINE compositor #-}
{-# NOINLINE shm #-}
{-# NOINLINE wmBase #-}
{-# NOINLINE seat #-}
{-# NOINLINE manager #-}
{-# NOINLINE device #-}
{-# NOINLINE surface #-}
{-# NOINLINE incoming #-}
{-# NOINLINE windowBuffer #-}

wantIcon, goAway, done :: IORef Bool
wantIcon = unsafePerformIO (newIORef False)
goAway = unsafePerformIO (newIORef False)
done = unsafePerformIO (newIORef False)
{-# NOINLINE wantIcon #-}
{-# NOINLINE goAway #-}
{-# NOINLINE done #-}

-- | The file descriptor which the dropped text is read from, or -1
reading :: IORef CInt
reading = unsafePerformIO (newIORef (-1))
{-# NOINLINE reading #-}

-- | The text which has been read so far, as bytes in reverse
text :: IORef [Int]
text = unsafePerformIO (newIORef [])
{-# NOINLINE text #-}

dragged :: String
dragged = "dragged from a Wayland client"

say :: String -> IO ()
say line = putStrLn line >> hFlush stdout

-- | Nothing may escape into C
guarded :: String -> IO () -> IO ()
guarded name action = do
  result <- try action
  case result of
    Left e -> hPutStrLn stderr (name ++ " failed: " ++ show (e :: SomeException))
    Right () -> pure ()

makeBuffer :: Int -> Int -> Word32 -> IO P
makeBuffer width height color = do
  let stride = width * 4
      size = stride * height
  fd <- withCString "dnd-client" $ \name -> c_memfdCreate name #{const MFD_CLOEXEC}
  cut <- if fd < 0 then pure (-1) else c_ftruncate fd (fromIntegral size)
  when (fd < 0 || cut /= 0) $ exitWith (ExitFailure 2)
  pixels <- c_mmap nullPtr (fromIntegral size) (#{const PROT_READ} + #{const PROT_WRITE}) #{const MAP_SHARED} fd 0
  when (pixels == nullPtr `plusPtr` (-1)) $ exitWith (ExitFailure 2)
  forM_ [0 .. width * height - 1] $ \i -> pokeElemOff (castPtr pixels :: Ptr Word32) i color
  pool <- readIORef shm >>= \s -> c_shmCreatePool s fd (fromIntegral size)
  buffer <- c_poolCreateBuffer pool 0 (fromIntegral width) (fromIntegral height) (fromIntegral stride) #{const WL_SHM_FORMAT_ARGB8888}
  c_poolDestroy pool
  _ <- c_close fd
  pure buffer

-- Callback types --------------------------------------------------------------------------------

type R0 = P -> P -> IO ()
type RW = P -> P -> Word32 -> IO ()
type RP = P -> P -> P -> IO ()
type RPI = P -> P -> P -> Int32 -> IO ()
type RWPII = P -> P -> Word32 -> P -> Int32 -> Int32 -> IO ()
type RWP = P -> P -> Word32 -> P -> IO ()
type RWII = P -> P -> Word32 -> Int32 -> Int32 -> IO ()
type RWWWW = P -> P -> Word32 -> Word32 -> Word32 -> Word32 -> IO ()
type RWWI = P -> P -> Word32 -> Word32 -> Int32 -> IO ()
type RWPIIP = P -> P -> Word32 -> P -> Int32 -> Int32 -> P -> IO ()
type RIIP = P -> P -> Int32 -> Int32 -> P -> IO ()
type RGlobal = P -> P -> Word32 -> P -> Word32 -> IO ()

foreign import ccall "wrapper" wrap0 :: R0 -> IO (FunPtr R0)
foreign import ccall "wrapper" wrapW :: RW -> IO (FunPtr RW)
foreign import ccall "wrapper" wrapP :: RP -> IO (FunPtr RP)
foreign import ccall "wrapper" wrapPI :: RPI -> IO (FunPtr RPI)
foreign import ccall "wrapper" wrapWPII :: RWPII -> IO (FunPtr RWPII)
foreign import ccall "wrapper" wrapWP :: RWP -> IO (FunPtr RWP)
foreign import ccall "wrapper" wrapWII :: RWII -> IO (FunPtr RWII)
foreign import ccall "wrapper" wrapWWWW :: RWWWW -> IO (FunPtr RWWWW)
foreign import ccall "wrapper" wrapWWI :: RWWI -> IO (FunPtr RWWI)
foreign import ccall "wrapper" wrapWPIIP :: RWPIIP -> IO (FunPtr RWPIIP)
foreign import ccall "wrapper" wrapIIP :: RIIP -> IO (FunPtr RIIP)
foreign import ccall "wrapper" wrapGlobal :: RGlobal -> IO (FunPtr RGlobal)

slot :: P -> Int -> (a -> IO (FunPtr a)) -> a -> IO ()
slot table offset wrap function = wrap function >>= pokeByteOff table offset

-- | The tables are made once and live as long as the process.
table :: Int -> IO P
table = callocBytes

-- The source --------------------------------------------------------------------------------------

sourceListener :: P
sourceListener = unsafePerformIO $ do
  t <- table #{size struct wl_data_source_listener}
  slot t #{offset struct wl_data_source_listener, target} wrapP (\_ _ _ -> pure ())
  slot t #{offset struct wl_data_source_listener, send} wrapPI $ \_ _ _ fd -> guarded "send" $ do
    _ <- withCString dragged $ \bytes -> c_write (fromIntegral fd) bytes (fromIntegral (length dragged))
    () <$ c_close (fromIntegral fd)
  slot t #{offset struct wl_data_source_listener, cancelled} wrap0 $ \_ source -> guarded "cancelled" $ say "CANCELLED" >> c_sourceDestroy source
  slot t #{offset struct wl_data_source_listener, dnd_drop_performed} wrap0 (\_ _ -> pure ())
  slot t #{offset struct wl_data_source_listener, dnd_finished} wrap0 $ \_ source -> guarded "finished" $ say "FINISHED" >> c_sourceDestroy source
  slot t #{offset struct wl_data_source_listener, action} wrapW (\_ _ _ -> pure ())
  pure t
{-# NOINLINE sourceListener #-}

-- The pointer -------------------------------------------------------------------------------------

pointerListener :: P
pointerListener = unsafePerformIO $ do
  t <- table #{size struct wl_pointer_listener}
  slot t #{offset struct wl_pointer_listener, enter} wrapWPII (\_ _ _ _ _ _ -> pure ())
  slot t #{offset struct wl_pointer_listener, leave} wrapWP (\_ _ _ _ -> pure ())
  slot t #{offset struct wl_pointer_listener, motion} wrapWII (\_ _ _ _ _ -> pure ())
  slot t #{offset struct wl_pointer_listener, button} wrapWWWW $ \_ _ serial _ button state -> guarded "button" $
    when (button == #{const BTN_LEFT} && state == #{const WL_POINTER_BUTTON_STATE_PRESSED}) $ do
      mgr <- readIORef manager
      source <- c_createDataSource mgr
      withCString "text/plain;charset=utf-8" (c_sourceOffer source)
      withCString "text/plain" (c_sourceOffer source)
      _ <- c_sourceAddListener source sourceListener nullPtr
      c_sourceSetActions source #{const WL_DATA_DEVICE_MANAGER_DND_ACTION_COPY}
      icon <- do
        wanted <- readIORef wantIcon
        if wanted
          then do
            made <- readIORef compositor >>= c_createSurface
            buffer <- makeBuffer 32 32 0xffff0000
            c_surfaceAttach made buffer 0 0
            c_surfaceCommit made
            pure made
          else pure nullPtr
      dev <- readIORef device
      origin <- readIORef surface
      c_startDrag dev source origin icon serial
      say "STARTED"
  slot t #{offset struct wl_pointer_listener, axis} wrapWWI (\_ _ _ _ _ -> pure ())
  pure t
{-# NOINLINE pointerListener #-}

seatListener :: P
seatListener = unsafePerformIO $ do
  t <- table #{size struct wl_seat_listener}
  slot t #{offset struct wl_seat_listener, capabilities} wrapW $ \_ s capabilities -> guarded "capabilities" $
    when (capabilities `div` #{const WL_SEAT_CAPABILITY_POINTER} `mod` 2 == 1) $ do
      pointer <- c_seatGetPointer s
      _ <- c_pointerAddListener pointer pointerListener nullPtr
      say "READY"
  slot t #{offset struct wl_seat_listener, name} wrapP (\_ _ _ -> pure ())
  pure t
{-# NOINLINE seatListener #-}

-- The target ----------------------------------------------------------------------------------------

offerListener :: P
offerListener = unsafePerformIO $ do
  t <- table #{size struct wl_data_offer_listener}
  slot t #{offset struct wl_data_offer_listener, offer} wrapP (\_ _ _ -> pure ())
  slot t #{offset struct wl_data_offer_listener, source_actions} wrapW (\_ _ _ -> pure ())
  slot t #{offset struct wl_data_offer_listener, action} wrapW (\_ _ _ -> pure ())
  pure t
{-# NOINLINE offerListener #-}

deviceListener :: P
deviceListener = unsafePerformIO $ do
  t <- table #{size struct wl_data_device_listener}
  slot t #{offset struct wl_data_device_listener, data_offer} wrapP $ \_ _ offer -> guarded "data_offer" (() <$ c_offerAddListener offer offerListener nullPtr)
  slot t #{offset struct wl_data_device_listener, enter} wrapWPIIP $ \_ _ serial _ _ _ offer -> guarded "enter" $ unless (offer == nullPtr) $ do
    writeIORef incoming offer
    withCString "text/plain;charset=utf-8" (c_offerAccept offer serial)
    c_offerSetActions offer #{const WL_DATA_DEVICE_MANAGER_DND_ACTION_COPY} #{const WL_DATA_DEVICE_MANAGER_DND_ACTION_COPY}
    say "ENTERED"
    away <- readIORef goAway
    when away takeNoInput
  slot t #{offset struct wl_data_device_listener, leave} wrap0 $ \_ _ -> guarded "leave" $ do
    offer <- readIORef incoming
    source <- readIORef reading
    -- A drop is followed by a leave too, and its offer is still read from then
    unless (offer == nullPtr || source >= 0) $ do
      c_offerDestroy offer
      writeIORef incoming nullPtr
      say "LEFT"
  slot t #{offset struct wl_data_device_listener, motion} wrapWII (\_ _ _ _ _ -> pure ())
  slot t #{offset struct wl_data_device_listener, drop} wrap0 $ \_ _ -> guarded "drop" $ do
    offer <- readIORef incoming
    unless (offer == nullPtr) $ allocaArray 2 $ \fds -> do
      r <- c_pipe2 fds #{const O_CLOEXEC}
      when (r /= 0) $ exitWith (ExitFailure 2)
      [readEnd, writeEnd] <- peekArray 2 fds
      withCString "text/plain;charset=utf-8" $ \mime -> c_offerReceive offer mime writeEnd
      _ <- c_close writeEnd
      writeIORef reading readEnd
  slot t #{offset struct wl_data_device_listener, selection} wrapP (\_ _ _ -> pure ())
  pure t
{-# NOINLINE deviceListener #-}

-- | Makes the input region of the window empty: the pointer is not over it any more.
takeNoInput :: IO ()
takeNoInput = do
  region <- readIORef compositor >>= c_createRegion
  made <- readIORef surface
  c_surfaceSetInputRegion made region
  c_regionDestroy region
  c_surfaceCommit made

-- The window ----------------------------------------------------------------------------------------

wmListener, xdgSurfaceListener, toplevelListener, registryListener :: P
wmListener = unsafePerformIO $ do
  t <- table #{size struct xdg_wm_base_listener}
  slot t #{offset struct xdg_wm_base_listener, ping} wrapW $ \_ base serial -> guarded "ping" (c_wmBasePong base serial)
  pure t
{-# NOINLINE wmListener #-}

xdgSurfaceListener = unsafePerformIO $ do
  t <- table #{size struct xdg_surface_listener}
  slot t #{offset struct xdg_surface_listener, configure} wrapW $ \_ s serial -> guarded "configure" $ do
    c_ackConfigure s serial
    made <- readIORef surface
    buffer <- readIORef windowBuffer
    c_surfaceAttach made buffer 0 0
    c_surfaceCommit made
  pure t
{-# NOINLINE xdgSurfaceListener #-}

toplevelListener = unsafePerformIO $ do
  t <- table #{size struct xdg_toplevel_listener}
  slot t #{offset struct xdg_toplevel_listener, configure} wrapIIP (\_ _ _ _ _ -> pure ())
  slot t #{offset struct xdg_toplevel_listener, close} wrap0 $ \_ _ -> writeIORef done True
  pure t
{-# NOINLINE toplevelListener #-}

registryListener = unsafePerformIO $ do
  t <- table #{size struct wl_registry_listener}
  slot t #{offset struct wl_registry_listener, global} wrapGlobal $ \_ registry name interface _ -> guarded "global" $ do
    wanted <- peekCString (castPtr interface)
    let named target = peekByteOff target #{offset struct wl_interface, name} >>= peekCString
        bind target version into = c_registryBind registry name target version >>= writeIORef into
    isCompositor <- (== wanted) <$> named compositorInterface
    isShm <- (== wanted) <$> named shmInterface
    isWmBase <- (== wanted) <$> named wmBaseInterface
    isSeat <- (== wanted) <$> named seatInterface
    isManager <- (== wanted) <$> named managerInterface
    if isCompositor then bind compositorInterface 4 compositor
    else if isShm then bind shmInterface 1 shm
    else if isWmBase then bind wmBaseInterface 1 wmBase
    else if isSeat then bind seatInterface 3 seat
    else when isManager $ bind managerInterface 3 manager
  slot t #{offset struct wl_registry_listener, global_remove} wrapW (\_ _ _ -> pure ())
  pure t
{-# NOINLINE registryListener #-}

-- Main ------------------------------------------------------------------------------------------------

main :: IO ()
main = do
  arguments <- getArgs
  writeIORef wantIcon (take 1 arguments == ["icon"])
  writeIORef goAway (take 1 arguments == ["away"])
  display <- c_connect nullPtr
  when (display == nullPtr) $ exitWith (ExitFailure 1)
  registry <- c_getRegistry display
  _ <- c_registryAddListener registry registryListener nullPtr
  _ <- c_roundtrip display
  found <- mapM readIORef [compositor, shm, wmBase, seat, manager]
  when (any (== nullPtr) found) $ exitWith (ExitFailure 1)
  [_, _, base, theSeat, mgr] <- pure found
  _ <- c_wmBaseAddListener base wmListener nullPtr
  _ <- c_seatAddListener theSeat seatListener nullPtr
  dev <- c_getDataDevice mgr theSeat
  writeIORef device dev
  _ <- c_deviceAddListener dev deviceListener nullPtr
  makeBuffer 400 300 0xff3060c0 >>= writeIORef windowBuffer
  made <- readIORef compositor >>= c_createSurface
  writeIORef surface made
  xdg <- c_getXdgSurface base made
  _ <- c_xdgSurfaceAddListener xdg xdgSurfaceListener nullPtr
  toplevel <- c_getToplevel xdg
  _ <- c_toplevelAddListener toplevel toplevelListener nullPtr
  withCString "dnd-client" (c_setTitle toplevel)
  c_surfaceCommit made
  loop display

loop :: P -> IO ()
loop display = do
  finished <- readIORef done
  unless finished $ do
    _ <- c_flush display
    let prepare = do
          r <- c_prepareRead display
          when (r /= 0) $ c_dispatchPending display >> prepare
    prepare
    fd <- c_getFd display
    source <- readIORef reading
    allocaBytes (2 * #{size struct pollfd}) $ \fds -> do
      let second = fds `plusPtr` #{size struct pollfd}
      pokeByteOff fds #{offset struct pollfd, fd} fd
      pokeByteOff fds #{offset struct pollfd, events} (#{const POLLIN} :: Int16)
      pokeByteOff second #{offset struct pollfd, fd} source
      pokeByteOff second #{offset struct pollfd, events} (#{const POLLIN} :: Int16)
      ready <- c_poll fds (if source >= 0 then 2 else 1) 100
      Errno e <- getErrno
      let Errno interrupted = eINTR
      when (ready < 0 && e /= interrupted) $ exitWith (ExitFailure 1)
      r0 <- peekByteOff fds #{offset struct pollfd, revents} :: IO Int16
      r1 <- peekByteOff second #{offset struct pollfd, revents} :: IO Int16
      if fromIntegral r0 `div` (#{const POLLIN} :: Int) `mod` 2 == 1 then () <$ c_readEvents display else c_cancelRead display
      _ <- c_dispatchPending display
      when (source >= 0 && r1 /= 0 && (fromIntegral r1 `mod` 2 == (1 :: Int) || fromIntegral r1 `div` (#{const POLLHUP} :: Int) `mod` 2 == 1)) $ drop' source
    loop display

-- | Reads what the source of the drop has written; at its end, says what was dropped
drop' :: CInt -> IO ()
drop' source = allocaBytes 4096 $ \buffer -> do
  n <- c_read source buffer 4095
  if n > 0
    then do
      bytes <- peekArray n (castPtr buffer :: Ptr Word8)
      modifyIORef' text (reverse (map fromIntegral bytes) ++)
    else when (n == 0) $ do
      collected <- reverse <$> readIORef text
      say ("DROPPED " ++ map toEnum collected)
      _ <- c_close source
      writeIORef reading (-1)
      offer <- readIORef incoming
      c_offerFinish offer
      c_offerDestroy offer
      writeIORef incoming nullPtr


