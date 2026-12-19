{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | A Wayland client for the tests, which runs in a thread of its own. The compositor of
-- the test runs in the thread of the test, and the two have to talk to each other: the
-- client waits in safe foreign calls, so that it runs at the same time as the compositor
-- (the test suite is @-threaded@). The test tells it what to do, and reads what it has
-- heard.
--
-- The client only does what the compositor asks of it and what the test says: it creates
-- windows, subsurfaces and popups, draws solid colors, and notes the events of the pointer
-- and the keyboard.
--
-- The code which @wayland-scanner@ makes of @xdg-shell@ and @viewporter@ (the interfaces) is
-- compiled from @cbits@; the rest of the client is here.
module TestClient
  ( Client,
    startClient,
    stopClient,
    WindowSpec (..),
    defaultWindow,
    openWindow,
    addSubsurface,
    openPopup,
    damageWindow,
    closeWindow,
    dropSubsurface,
    ClientState (..),
    clientState,
  )
where

#define _GNU_SOURCE
#include <poll.h>
#include <sys/eventfd.h>
#include <sys/mman.h>
#include <wayland-client.h>
#include "viewporter-client-protocol.h"
#include "xdg-shell-client-protocol.h"

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
    ( MVar,
      modifyMVar,
      modifyMVar_,
      newEmptyMVar,
      newMVar,
      putMVar,
      readMVar,
      takeMVar )
import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, unless, when)
import Data.IORef
    ( IORef, newIORef, readIORef, writeIORef, modifyIORef' )
import Data.Int (Int16, Int32)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Word (Word32, Word64)
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.C.Types (CInt (..), CSize (..))
import Foreign.Marshal.Alloc (alloca, allocaBytes, callocBytes)
import Foreign.Ptr (FunPtr, Ptr, castPtr, nullPtr, plusPtr)
import Foreign.StablePtr (castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)
import Foreign.Storable (poke, peekByteOff, pokeByteOff, pokeElemOff)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

type P = Ptr ()

-- | The client: what it is connected to, what it has heard, and the commands which it has
-- not run yet. The test sees it as a pointer.
data Client

data C = C
  { cDisplay :: P,
    cWake :: CInt,
    -- | The stable pointer to this record, which is the user data of every listener
    cSelf :: IORef P,
    cMade :: IORef Made,
    cHeard :: MVar ClientState,
    cQueue :: MVar [Command],
    cQuit :: IORef Bool,
    cDone :: MVar ()
  }

-- | A command of the test, with its numbers and its two texts
data Command = Command Int [Int] String String

data Popup = Popup {pSurface, pXdgSurface, pPopup :: P, pWidth, pHeight, pColor :: Int, pAttached :: Bool}

-- | What the client has made, and what it has bound: only the thread of the client reads and
-- writes it.
data Made = Made
  { mCompositor, mSubcompositor, mShm, mWmBase, mSeat, mOutput, mViewporter, mViewport, mPointer, mKeyboard :: P,
    mSurface, mXdgSurface, mToplevel :: P,
    mBufferWidth, mBufferHeight, mColor, mScale, mDstWidth, mDstHeight :: Int,
    mOpaque, mAttached :: Bool,
    mGeometry :: (Int, Int, Int, Int),
    mLastBuffer, mSubSurface, mSubsurface, mCursorSurface :: P,
    mPopups :: [Popup]
  }

emptyPopup :: Popup
emptyPopup = Popup nullPtr nullPtr nullPtr 0 0 0 False

emptyMade :: Made
emptyMade = Made n n n n n n n n n n n n n 0 0 0 1 0 0 False False (0, 0, 0, 0) n n n n [emptyPopup, emptyPopup]
  where
    n = nullPtr

-- Calls of libwayland and of the protocols ----------------------------------------------------
-- None of the unsafe ones dispatches events, so no listener runs inside of them.

foreign import capi unsafe "wayland-client.h wl_display_connect" c_displayConnect :: CString -> IO P
foreign import capi unsafe "wayland-client.h wl_display_disconnect" c_displayDisconnect :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_display_get_registry" c_getRegistry :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_registry_add_listener" c_registryAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_registry_bind" c_registryBind :: P -> Word32 -> P -> Word32 -> IO P
foreign import capi unsafe "wayland-client.h wl_display_prepare_read" c_prepareRead :: P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_display_flush" c_flush :: P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_display_get_fd" c_getFd :: P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_display_read_events" c_readEvents :: P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_display_cancel_read" c_cancelRead :: P -> IO ()

-- Safe: they run the listeners, which are Haskell.
foreign import capi safe "wayland-client.h wl_display_roundtrip" c_roundtrip :: P -> IO CInt
foreign import capi safe "wayland-client.h wl_display_dispatch_pending" c_dispatchPending :: P -> IO CInt
-- Safe: it waits.
foreign import capi safe "poll.h poll" c_poll :: P -> CSize -> CInt -> IO CInt

foreign import capi unsafe "sys/eventfd.h eventfd" c_eventfd :: CInt -> CInt -> IO CInt
foreign import capi unsafe "unistd.h read" c_read :: CInt -> P -> CSize -> IO Int
foreign import capi unsafe "unistd.h write" c_write :: CInt -> P -> CSize -> IO Int
foreign import capi unsafe "unistd.h close" c_close :: CInt -> IO CInt
foreign import capi unsafe "unistd.h ftruncate" c_ftruncate :: CInt -> CInt -> IO CInt
foreign import capi unsafe "sys/mman.h memfd_create" c_memfdCreate :: CString -> CInt -> IO CInt
foreign import capi unsafe "sys/mman.h mmap" c_mmap :: P -> CSize -> CInt -> CInt -> CInt -> CInt -> IO P
foreign import capi unsafe "sys/mman.h munmap" c_munmap :: P -> CSize -> IO CInt

foreign import capi unsafe "wayland-client.h wl_compositor_create_surface" c_createSurface :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_surface_commit" c_surfaceCommit :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_surface_attach" c_surfaceAttach :: P -> P -> Int32 -> Int32 -> IO ()
foreign import capi unsafe "wayland-client.h wl_surface_damage_buffer" c_surfaceDamageBuffer :: P -> Int32 -> Int32 -> Int32 -> Int32 -> IO ()
foreign import capi unsafe "wayland-client.h wl_surface_frame" c_surfaceFrame :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_surface_set_buffer_scale" c_surfaceSetBufferScale :: P -> Int32 -> IO ()
foreign import capi unsafe "wayland-client.h wl_surface_destroy" c_surfaceDestroy :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_callback_add_listener" c_callbackAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_callback_destroy" c_callbackDestroy :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_shm_create_pool" c_shmCreatePool :: P -> CInt -> Int32 -> IO P
foreign import capi unsafe "wayland-client.h wl_shm_pool_create_buffer" c_poolCreateBuffer :: P -> Int32 -> Int32 -> Int32 -> Int32 -> Word32 -> IO P
foreign import capi unsafe "wayland-client.h wl_shm_pool_destroy" c_poolDestroy :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_buffer_destroy" c_bufferDestroy :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_subcompositor_get_subsurface" c_getSubsurface :: P -> P -> P -> IO P
foreign import capi unsafe "wayland-client.h wl_subsurface_set_position" c_subsurfaceSetPosition :: P -> Int32 -> Int32 -> IO ()
foreign import capi unsafe "wayland-client.h wl_subsurface_set_desync" c_subsurfaceSetDesync :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_subsurface_destroy" c_subsurfaceDestroy :: P -> IO ()
foreign import capi unsafe "wayland-client.h wl_seat_add_listener" c_seatAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_seat_get_pointer" c_seatGetPointer :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_seat_get_keyboard" c_seatGetKeyboard :: P -> IO P
foreign import capi unsafe "wayland-client.h wl_pointer_add_listener" c_pointerAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_pointer_set_cursor" c_pointerSetCursor :: P -> Word32 -> P -> Int32 -> Int32 -> IO ()
foreign import capi unsafe "wayland-client.h wl_keyboard_add_listener" c_keyboardAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "wayland-client.h wl_output_add_listener" c_outputAddListener :: P -> P -> P -> IO CInt

foreign import capi unsafe "xdg-shell-client-protocol.h xdg_wm_base_add_listener" c_wmBaseAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_wm_base_pong" c_wmBasePong :: P -> Word32 -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_wm_base_get_xdg_surface" c_getXdgSurface :: P -> P -> IO P
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_wm_base_create_positioner" c_createPositioner :: P -> IO P
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_surface_add_listener" c_xdgSurfaceAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_surface_ack_configure" c_ackConfigure :: P -> Word32 -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_surface_get_toplevel" c_getToplevel :: P -> IO P
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_surface_get_popup" c_getPopup :: P -> P -> P -> IO P
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_surface_set_window_geometry" c_setWindowGeometry :: P -> Int32 -> Int32 -> Int32 -> Int32 -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_surface_destroy" c_xdgSurfaceDestroy :: P -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_toplevel_add_listener" c_toplevelAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_toplevel_set_app_id" c_setAppId :: P -> CString -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_toplevel_set_title" c_setTitle :: P -> CString -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_toplevel_destroy" c_toplevelDestroy :: P -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_popup_add_listener" c_popupAddListener :: P -> P -> P -> IO CInt
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_positioner_set_size" c_positionerSetSize :: P -> Int32 -> Int32 -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_positioner_set_anchor_rect" c_positionerSetAnchorRect :: P -> Int32 -> Int32 -> Int32 -> Int32 -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_positioner_set_offset" c_positionerSetOffset :: P -> Int32 -> Int32 -> IO ()
foreign import capi unsafe "xdg-shell-client-protocol.h xdg_positioner_destroy" c_positionerDestroy :: P -> IO ()
foreign import capi unsafe "viewporter-client-protocol.h wp_viewporter_get_viewport" c_getViewport :: P -> P -> IO P
foreign import capi unsafe "viewporter-client-protocol.h wp_viewport_set_destination" c_viewportSetDestination :: P -> Int32 -> Int32 -> IO ()

-- The interfaces, in libwayland and in the code of the scanner
foreign import ccall unsafe "&wl_compositor_interface" compositorInterface :: P
foreign import ccall unsafe "&wl_subcompositor_interface" subcompositorInterface :: P
foreign import ccall unsafe "&wl_shm_interface" shmInterface :: P
foreign import ccall unsafe "&wl_seat_interface" seatInterface :: P
foreign import ccall unsafe "&wl_output_interface" outputInterface :: P
foreign import ccall unsafe "&xdg_wm_base_interface" wmBaseInterface :: P
foreign import ccall unsafe "&wp_viewporter_interface" viewporterInterface :: P

-- The state ---------------------------------------------------------------------------------

blank :: ClientState
blank = ClientState (0, 0) False False False (0, False) 0 (0, False) False 0 0 0 0 (0, 0) 0 0 0 (0, 0) 0

heard :: C -> (ClientState -> ClientState) -> IO ()
heard c f = modifyMVar_ (cHeard c) (pure . f)

made :: C -> (Made -> Made) -> IO ()
made c = modifyIORef' (cMade c)

look :: C -> (Made -> a) -> IO a
look c f = f <$> readIORef (cMade c)

-- | @wl_fixed_to_double@: 24.8 fixed point
fixed :: Int32 -> Double
fixed value = fromIntegral value / 256

-- | Nothing may escape into C: say it, and go on
guarded :: String -> IO () -> IO ()
guarded name action = do
  result <- try action
  case result of
    Left e -> hPutStrLn stderr ("[test client] " ++ name ++ " failed: " ++ show (e :: SomeException))
    Right () -> pure ()

clientOf :: P -> IO C
clientOf = deRefStablePtr . castPtrToStablePtr

-- | The user data of the listeners of a client
userDataOf :: C -> IO P
userDataOf = readIORef . cSelf

-- Buffers -------------------------------------------------------------------------------------

-- | A buffer of one color, with a box of another, in shared memory. Null if there is no memory.
boxedBuffer :: C -> Int -> Int -> Word32 -> (Int, Int, Int, Int) -> Word32 -> Bool -> IO P
boxedBuffer c width height color (bx, by, bw, bh) boxColor opaque = do
  let stride = width * 4
      size = stride * height
  fd <- withCString "hswlroots-test-client" $ \name -> c_memfdCreate name #{const MFD_CLOEXEC}
  cut <- if fd < 0 then pure (-1) else c_ftruncate fd (fromIntegral size)
  if fd < 0 || cut < 0
    then pure nullPtr
    else do
      pixels <- c_mmap nullPtr (fromIntegral size) (#{const PROT_READ} + #{const PROT_WRITE}) #{const MAP_SHARED} fd 0
      if pixels == nullPtr `plusPtr` (-1)
        then pure nullPtr
        else do
          forM_ [0 .. height - 1] $ \y -> forM_ [0 .. width - 1] $ \x ->
            pokeElemOff (castPtr pixels :: Ptr Word32) (y * width + x) $
              if x >= bx && x < bx + bw && y >= by && y < by + bh then boxColor else color
          _ <- c_munmap pixels (fromIntegral size)
          shm <- look c mShm
          pool <- c_shmCreatePool shm fd (fromIntegral size)
          buffer <- c_poolCreateBuffer pool 0 (fromIntegral width) (fromIntegral height) (fromIntegral stride) (if opaque then #{const WL_SHM_FORMAT_XRGB8888} else #{const WL_SHM_FORMAT_ARGB8888})
          c_poolDestroy pool
          _ <- c_close fd
          pure buffer

-- | A buffer of one color
solidBuffer :: C -> Int -> Int -> Word32 -> Bool -> IO P
solidBuffer c width height color = boxedBuffer c width height color (-1, -1, 0, 0) color

-- Listeners -----------------------------------------------------------------------------------
-- The tables are the same for every client, so they are made once and never freed. The user data
-- of every listener is the client.

type Raw0 = P -> P -> IO ()
type RawW = P -> P -> Word32 -> IO ()
type RawP = P -> P -> P -> IO ()
type RawII = P -> P -> Int32 -> Int32 -> IO ()
type RawIIP = P -> P -> Int32 -> Int32 -> P -> IO ()
type RawIIII = P -> P -> Int32 -> Int32 -> Int32 -> Int32 -> IO ()
type RawI = P -> P -> Int32 -> IO ()
type RawWW = P -> P -> Word32 -> Word32 -> IO ()
type RawWI = P -> P -> Word32 -> Int32 -> IO ()
type RawWPII = P -> P -> Word32 -> P -> Int32 -> Int32 -> IO ()
type RawWP = P -> P -> Word32 -> P -> IO ()
type RawWII = P -> P -> Word32 -> Int32 -> Int32 -> IO ()
type RawWWWW = P -> P -> Word32 -> Word32 -> Word32 -> Word32 -> IO ()
type RawWWI = P -> P -> Word32 -> Word32 -> Int32 -> IO ()
type RawWIW = P -> P -> Word32 -> Int32 -> Word32 -> IO ()
type RawWPP = P -> P -> Word32 -> P -> P -> IO ()
type RawWWWWW = P -> P -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> IO ()
type RawGeometry = P -> P -> Int32 -> Int32 -> Int32 -> Int32 -> Int32 -> P -> P -> Int32 -> IO ()
type RawMode = P -> P -> Word32 -> Int32 -> Int32 -> Int32 -> IO ()
type RawGlobal = P -> P -> Word32 -> P -> Word32 -> IO ()

foreign import ccall "wrapper" wrap0 :: Raw0 -> IO (FunPtr Raw0)
foreign import ccall "wrapper" wrapW :: RawW -> IO (FunPtr RawW)
foreign import ccall "wrapper" wrapP :: RawP -> IO (FunPtr RawP)
foreign import ccall "wrapper" wrapII :: RawII -> IO (FunPtr RawII)
foreign import ccall "wrapper" wrapIIP :: RawIIP -> IO (FunPtr RawIIP)
foreign import ccall "wrapper" wrapIIII :: RawIIII -> IO (FunPtr RawIIII)
foreign import ccall "wrapper" wrapI :: RawI -> IO (FunPtr RawI)
foreign import ccall "wrapper" wrapWW :: RawWW -> IO (FunPtr RawWW)
foreign import ccall "wrapper" wrapWI :: RawWI -> IO (FunPtr RawWI)
foreign import ccall "wrapper" wrapWPII :: RawWPII -> IO (FunPtr RawWPII)
foreign import ccall "wrapper" wrapWP :: RawWP -> IO (FunPtr RawWP)
foreign import ccall "wrapper" wrapWII :: RawWII -> IO (FunPtr RawWII)
foreign import ccall "wrapper" wrapWWWW :: RawWWWW -> IO (FunPtr RawWWWW)
foreign import ccall "wrapper" wrapWWI :: RawWWI -> IO (FunPtr RawWWI)
foreign import ccall "wrapper" wrapWIW :: RawWIW -> IO (FunPtr RawWIW)
foreign import ccall "wrapper" wrapWPP :: RawWPP -> IO (FunPtr RawWPP)
foreign import ccall "wrapper" wrapWWWWW :: RawWWWWW -> IO (FunPtr RawWWWWW)
foreign import ccall "wrapper" wrapGeometry :: RawGeometry -> IO (FunPtr RawGeometry)
foreign import ccall "wrapper" wrapMode :: RawMode -> IO (FunPtr RawMode)
foreign import ccall "wrapper" wrapGlobal :: RawGlobal -> IO (FunPtr RawGlobal)

-- | Puts a made callback in a slot of a table
slot :: P -> Int -> (a -> IO (FunPtr a)) -> a -> IO ()
slot table offset wrap function = wrap function >>= pokeByteOff table offset

-- | The body of a listener which has the client for its user data
withClient :: String -> (C -> IO ()) -> P -> IO ()
withClient name action userData = guarded name (clientOf userData >>= action)

hasBit :: Word32 -> Word32 -> Bool
hasBit value bit = value `div` bit `mod` 2 == 1

{-# NOINLINE wmBaseListener #-}
wmBaseListener :: P
wmBaseListener = unsafePerformIO $ do
  table <- callocBytes #{size struct xdg_wm_base_listener}
  slot table #{offset struct xdg_wm_base_listener, ping} wrapW $ \_ wmBase serial -> guarded "ping" (c_wmBasePong wmBase serial)
  pure table

-- | A frame callback tells that the compositor has let the surface draw its next frame.
{-# NOINLINE frameListener #-}
frameListener :: P
frameListener = unsafePerformIO $ do
  table <- callocBytes #{size struct wl_callback_listener}
  slot table #{offset struct wl_callback_listener, done} wrapW $ \userData callback _ ->
    withClient "frame done" (\c -> heard c (\s -> s {stateFrames = stateFrames s + 1}) >> c_callbackDestroy callback) userData
  pure table

attachWindow :: C -> IO ()
attachWindow c = do
  m <- readIORef (cMade c)
  userData <- userDataOf c
  buffer <- solidBuffer c (mBufferWidth m) (mBufferHeight m) (fromIntegral (mColor m)) (mOpaque m)
  when (mScale m > 1) $ c_surfaceSetBufferScale (mSurface m) (fromIntegral (mScale m))
  when (mDstWidth m > 0 && mViewporter m /= nullPtr && mViewport m == nullPtr) $ do
    viewport <- c_getViewport (mViewporter m) (mSurface m)
    made c (\x -> x {mViewport = viewport})
    c_viewportSetDestination viewport (fromIntegral (mDstWidth m)) (fromIntegral (mDstHeight m))
  c_surfaceAttach (mSurface m) buffer 0 0
  c_surfaceDamageBuffer (mSurface m) 0 0 (fromIntegral (mBufferWidth m)) (fromIntegral (mBufferHeight m))
  made c (\x -> x {mLastBuffer = buffer})
  let (gx, gy, gw, gh) = mGeometry m
  when (gw > 0) $ c_setWindowGeometry (mXdgSurface m) (fromIntegral gx) (fromIntegral gy) (fromIntegral gw) (fromIntegral gh)
  callback <- c_surfaceFrame (mSurface m)
  _ <- c_callbackAddListener callback frameListener userData
  c_surfaceCommit (mSurface m)
  made c (\x -> x {mAttached = True})

{-# NOINLINE xdgSurfaceListener #-}
xdgSurfaceListener :: P
xdgSurfaceListener = unsafePerformIO $ do
  table <- callocBytes #{size struct xdg_surface_listener}
  slot table #{offset struct xdg_surface_listener, configure} wrapW $ \userData surface serial ->
    withClient "xdg surface configure" (\c -> do
      c_ackConfigure surface serial
      heard c (\s -> s {stateConfigures = stateConfigures s + 1})
      m <- readIORef (cMade c)
      when (not (mAttached m) && mBufferWidth m > 0) $ attachWindow c) userData
  pure table

-- | The window is gone: what the client made for it goes with it
dropWindow :: C -> IO ()
dropWindow c = do
  m <- readIORef (cMade c)
  c_toplevelDestroy (mToplevel m)
  c_xdgSurfaceDestroy (mXdgSurface m)
  c_surfaceDestroy (mSurface m)
  made c (\x -> x {mToplevel = nullPtr, mXdgSurface = nullPtr, mSurface = nullPtr})

{-# NOINLINE toplevelListener #-}
toplevelListener :: P
toplevelListener = unsafePerformIO $ do
  table <- callocBytes #{size struct xdg_toplevel_listener}
  slot table #{offset struct xdg_toplevel_listener, configure} wrapIIP $ \userData _ width height states ->
    withClient "toplevel configure" (\c -> do
      size <- peekByteOff states #{offset struct wl_array, size} :: IO CSize
      base <- peekByteOff states #{offset struct wl_array, data} :: IO P
      entries <- mapM (\i -> peekByteOff base (i * 4) :: IO Word32) [0 .. fromIntegral size `div` 4 - 1]
      let activated = #{const XDG_TOPLEVEL_STATE_ACTIVATED} `elem` entries
      heard c (\s -> s {stateConfigureSize = (fromIntegral width, fromIntegral height), stateActivated = activated})) userData
  slot table #{offset struct xdg_toplevel_listener, close} wrap0 $ \userData _ ->
    withClient "toplevel close" (\c -> do
      heard c (\s -> s {stateCloseRequested = True})
      -- A window which is asked to close, does
      dropWindow c) userData
  slot table #{offset struct xdg_toplevel_listener, configure_bounds} wrapII (\_ _ _ _ -> pure ())
  slot table #{offset struct xdg_toplevel_listener, wm_capabilities} wrapP (\_ _ _ -> pure ())
  pure table

setPopup :: C -> Int -> (Popup -> Popup) -> IO ()
setPopup c i f = made c (\m -> m {mPopups = [if j == i then f p else p | (j, p) <- zip [0 ..] (mPopups m)]})

-- | A popup is shown once the compositor has configured it.
{-# NOINLINE popupXdgListener #-}
popupXdgListener :: P
popupXdgListener = unsafePerformIO $ do
  table <- callocBytes #{size struct xdg_surface_listener}
  slot table #{offset struct xdg_surface_listener, configure} wrapW $ \userData surface serial ->
    withClient "popup configure" (\c -> do
      c_ackConfigure surface serial
      forM_ [0, 1] $ \i -> do
        popup <- (!! i) <$> look c mPopups
        when (pXdgSurface popup == surface && not (pAttached popup) && pWidth popup > 0) $ do
          buffer <- solidBuffer c (pWidth popup) (pHeight popup) (fromIntegral (pColor popup)) False
          c_surfaceAttach (pSurface popup) buffer 0 0
          c_surfaceDamageBuffer (pSurface popup) 0 0 (fromIntegral (pWidth popup)) (fromIntegral (pHeight popup))
          c_surfaceCommit (pSurface popup)
          setPopup c i (\p -> p {pAttached = True})
          heard c (\s -> s {statePopupsConfigured = statePopupsConfigured s + 1})) userData
  pure table

{-# NOINLINE popupListener #-}
popupListener :: P
popupListener = unsafePerformIO $ do
  table <- callocBytes #{size struct xdg_popup_listener}
  slot table #{offset struct xdg_popup_listener, configure} wrapIIII (\_ _ _ _ _ _ -> pure ())
  slot table #{offset struct xdg_popup_listener, popup_done} wrap0 (\_ _ -> pure ())
  slot table #{offset struct xdg_popup_listener, repositioned} wrapW (\_ _ _ -> pure ())
  pure table

-- | The pointer. When it enters a surface, the client asks for a cursor of its own.
{-# NOINLINE pointerListener #-}
pointerListener :: P
pointerListener = unsafePerformIO $ do
  table <- callocBytes #{size struct wl_pointer_listener}
  slot table #{offset struct wl_pointer_listener, enter} wrapWPII $ \userData pointer serial _ x y ->
    withClient "pointer enter" (\c -> do
      heard c (\s -> s {statePointerEntered = True, statePointer = (fixed x, fixed y)})
      existing <- look c mCursorSurface
      when (existing == nullPtr) $ do
        compositor <- look c mCompositor
        surface <- c_createSurface compositor
        made c (\m -> m {mCursorSurface = surface})
        buffer <- solidBuffer c 8 8 0xffff00ff False
        c_surfaceAttach surface buffer 0 0
        c_surfaceCommit surface
      cursor <- look c mCursorSurface
      c_pointerSetCursor pointer serial cursor 3 4) userData
  slot table #{offset struct wl_pointer_listener, leave} wrapWP $ \userData _ _ _ ->
    withClient "pointer leave" (\c -> heard c (\s -> s {statePointerEntered = False})) userData
  slot table #{offset struct wl_pointer_listener, motion} wrapWII $ \userData _ _ x y ->
    withClient "pointer motion" (\c -> heard c (\s -> s {statePointer = (fixed x, fixed y), statePointerMotions = statePointerMotions s + 1})) userData
  slot table #{offset struct wl_pointer_listener, button} wrapWWWW $ \userData _ _ _ button state ->
    withClient "pointer button" (\c -> heard c (\s -> s {stateButton = (fromIntegral button, state /= 0)})) userData
  slot table #{offset struct wl_pointer_listener, axis} wrapWWI $ \userData _ _ _ value ->
    withClient "pointer axis" (\c -> heard c (\s -> s {stateAxisValue = stateAxisValue s + fixed value, stateAxisEvents = stateAxisEvents s + 1})) userData
  slot table #{offset struct wl_pointer_listener, frame} wrap0 (\_ _ -> pure ())
  slot table #{offset struct wl_pointer_listener, axis_source} wrapW (\_ _ _ -> pure ())
  slot table #{offset struct wl_pointer_listener, axis_stop} wrapWW (\_ _ _ _ -> pure ())
  slot table #{offset struct wl_pointer_listener, axis_discrete} wrapWI (\_ _ _ _ -> pure ())
  slot table #{offset struct wl_pointer_listener, axis_value120} wrapWI (\_ _ _ _ -> pure ())
  slot table #{offset struct wl_pointer_listener, axis_relative_direction} wrapWW (\_ _ _ _ -> pure ())
  pure table

{-# NOINLINE keyboardListener #-}
keyboardListener :: P
keyboardListener = unsafePerformIO $ do
  table <- callocBytes #{size struct wl_keyboard_listener}
  slot table #{offset struct wl_keyboard_listener, keymap} wrapWIW $ \_ _ _ fd _ -> guarded "keymap" (() <$ c_close (fromIntegral fd))
  slot table #{offset struct wl_keyboard_listener, enter} wrapWPP $ \userData _ _ _ _ ->
    withClient "keyboard enter" (\c -> heard c (\s -> s {stateKeyboardEntered = True})) userData
  slot table #{offset struct wl_keyboard_listener, leave} wrapWP $ \userData _ _ _ ->
    withClient "keyboard leave" (\c -> heard c (\s -> s {stateKeyboardEntered = False})) userData
  slot table #{offset struct wl_keyboard_listener, key} wrapWWWW $ \userData _ _ _ key state ->
    withClient "key" (\c -> heard c (\s -> s {stateKey = (fromIntegral key, state /= 0)})) userData
  slot table #{offset struct wl_keyboard_listener, modifiers} wrapWWWWW $ \userData _ _ depressed _ _ _ ->
    withClient "modifiers" (\c -> heard c (\s -> s {stateModifiers = fromIntegral depressed})) userData
  slot table #{offset struct wl_keyboard_listener, repeat_info} wrapII (\_ _ _ _ -> pure ())
  pure table

{-# NOINLINE seatListener #-}
seatListener :: P
seatListener = unsafePerformIO $ do
  table <- callocBytes #{size struct wl_seat_listener}
  slot table #{offset struct wl_seat_listener, capabilities} wrapW $ \userData seat capabilities ->
    withClient "seat capabilities" (\c -> do
      pointer <- look c mPointer
      when (capabilities `hasBit` #{const WL_SEAT_CAPABILITY_POINTER} && pointer == nullPtr) $ do
        new <- c_seatGetPointer seat
        made c (\m -> m {mPointer = new})
        () <$ c_pointerAddListener new pointerListener userData
      keyboard <- look c mKeyboard
      when (capabilities `hasBit` #{const WL_SEAT_CAPABILITY_KEYBOARD} && keyboard == nullPtr) $ do
        new <- c_seatGetKeyboard seat
        made c (\m -> m {mKeyboard = new})
        () <$ c_keyboardAddListener new keyboardListener userData) userData
  slot table #{offset struct wl_seat_listener, name} wrapP (\_ _ _ -> pure ())
  pure table

-- | What the client hears of the output: its scale, and the size of its current mode in
-- pixels. The scale is 1 until the output says otherwise.
{-# NOINLINE outputListener #-}
outputListener :: P
outputListener = unsafePerformIO $ do
  table <- callocBytes #{size struct wl_output_listener}
  slot table #{offset struct wl_output_listener, geometry} wrapGeometry (\_ _ _ _ _ _ _ _ _ _ -> pure ())
  slot table #{offset struct wl_output_listener, mode} wrapMode $ \userData _ flags width height _ ->
    withClient "output mode" (\c ->
      when (flags `hasBit` #{const WL_OUTPUT_MODE_CURRENT}) $ heard c (\s -> s {stateOutputSize = (fromIntegral width, fromIntegral height)})) userData
  slot table #{offset struct wl_output_listener, done} wrap0 $ \userData _ ->
    withClient "output done" (\c -> heard c (\s -> s {stateOutputDone = stateOutputDone s + 1})) userData
  slot table #{offset struct wl_output_listener, scale} wrapI $ \userData _ factor ->
    withClient "output scale" (\c -> heard c (\s -> s {stateOutputScale = fromIntegral factor})) userData
  slot table #{offset struct wl_output_listener, name} wrapP (\_ _ _ -> pure ())
  slot table #{offset struct wl_output_listener, description} wrapP (\_ _ _ -> pure ())
  pure table

interfaceName :: P -> IO String
interfaceName interface = peekByteOff interface #{offset struct wl_interface, name} >>= peekCString

{-# NOINLINE registryListener #-}
registryListener :: P
registryListener = unsafePerformIO $ do
  table <- callocBytes #{size struct wl_registry_listener}
  slot table #{offset struct wl_registry_listener, global} wrapGlobal $ \userData registry name interface version ->
    withClient "registry global" (\c -> do
      text <- peekCString (castPtr interface)
      let bind target v = c_registryBind registry name target v
          is target = (== text) <$> interfaceName target
      output <- look c mOutput
      isCompositor <- is compositorInterface
      isSubcompositor <- is subcompositorInterface
      isShm <- is shmInterface
      isWmBase <- is wmBaseInterface
      isSeat <- is seatInterface
      isViewporter <- is viewporterInterface
      isOutput <- is outputInterface
      if isCompositor then bind compositorInterface 4 >>= \p -> made c (\m -> m {mCompositor = p})
      else if isSubcompositor then bind subcompositorInterface 1 >>= \p -> made c (\m -> m {mSubcompositor = p})
      else if isShm then bind shmInterface 1 >>= \p -> made c (\m -> m {mShm = p})
      else if isWmBase then do
        p <- bind wmBaseInterface 1
        made c (\m -> m {mWmBase = p})
        () <$ c_wmBaseAddListener p wmBaseListener userData
      else if isSeat then do
        p <- bind seatInterface 5
        made c (\m -> m {mSeat = p})
        () <$ c_seatAddListener p seatListener userData
      else if isViewporter then bind viewporterInterface 1 >>= \p -> made c (\m -> m {mViewporter = p})
      else when (isOutput && output == nullPtr) $ do
        p <- bind outputInterface (min version 4)
        made c (\m -> m {mOutput = p})
        () <$ c_outputAddListener p outputListener userData) userData
  slot table #{offset struct wl_registry_listener, global_remove} wrapW (\_ _ _ -> pure ())
  pure table

-- Commands ------------------------------------------------------------------------------------

runWindow :: C -> [Int] -> String -> String -> IO ()
runWindow c args appId title = do
  let (bw, bh, g0, g1, g2, g3, color, opaque, scale, dw, dh) = case args of
        (a : b : d : e : f : g : h : i : j : k : l : _) -> (a, b, d, e, f, g, h, i, j, k, l)
        _ -> error "runWindow: eleven numbers are needed"
  made c (\m -> m {mBufferWidth = bw, mBufferHeight = bh, mGeometry = (g0, g1, g2, g3), mColor = color, mOpaque = opaque /= 0, mScale = scale, mDstWidth = dw, mDstHeight = dh})
  m <- readIORef (cMade c)
  surface <- c_createSurface (mCompositor m)
  xdg <- c_getXdgSurface (mWmBase m) surface
  userData <- userDataOf c
  _ <- c_xdgSurfaceAddListener xdg xdgSurfaceListener userData
  toplevel <- c_getToplevel xdg
  _ <- c_toplevelAddListener toplevel toplevelListener userData
  made c (\x -> x {mSurface = surface, mXdgSurface = xdg, mToplevel = toplevel})
  unless (null appId) $ withCString appId (c_setAppId toplevel)
  unless (null title) $ withCString title (c_setTitle toplevel)
  -- The first commit has no buffer. The window gets one when it has been configured.
  c_surfaceCommit surface

runSubsurface :: C -> [Int] -> IO ()
runSubsurface c args = do
  let (x, y, w, h, color) = case args of
        (a : b : d : e : f : _) -> (a, b, d, e, f)
        _ -> error "runSubsurface: five numbers are needed"
  m <- readIORef (cMade c)
  surface <- c_createSurface (mCompositor m)
  sub <- c_getSubsurface (mSubcompositor m) surface (mSurface m)
  made c (\z -> z {mSubSurface = surface, mSubsurface = sub})
  c_subsurfaceSetPosition sub (fromIntegral x) (fromIntegral y)
  c_subsurfaceSetDesync sub
  buffer <- solidBuffer c w h (fromIntegral color) False
  c_surfaceAttach surface buffer 0 0
  c_surfaceDamageBuffer surface 0 0 (fromIntegral w) (fromIntegral h)
  c_surfaceCommit surface
  -- The position takes effect with a commit of the parent
  c_surfaceCommit (mSurface m)

runPopup :: C -> [Int] -> IO ()
runPopup c args = do
  let (ax, ay, aw, ah, w, h, ox, oy, color, ofPopup) = case args of
        (a : b : d : e : f : g : h' : i : j : k : _) -> (a, b, d, e, f, g, h', i, j, k)
        _ -> error "runPopup: ten numbers are needed"
      slotNumber = if ofPopup /= 0 then 1 else 0 :: Int
  m <- readIORef (cMade c)
  let parent = if slotNumber == 1 then maybe nullPtr pXdgSurface (listToMaybe (mPopups m)) else mXdgSurface m
  positioner <- c_createPositioner (mWmBase m)
  c_positionerSetSize positioner (fromIntegral w) (fromIntegral h)
  c_positionerSetAnchorRect positioner (fromIntegral ax) (fromIntegral ay) (fromIntegral aw) (fromIntegral ah)
  c_positionerSetOffset positioner (fromIntegral ox) (fromIntegral oy)
  surface <- c_createSurface (mCompositor m)
  xdg <- c_getXdgSurface (mWmBase m) surface
  userData <- userDataOf c
  _ <- c_xdgSurfaceAddListener xdg popupXdgListener userData
  popup <- c_getPopup xdg parent positioner
  _ <- c_popupAddListener popup popupListener userData
  setPopup c slotNumber (\p -> p {pWidth = w, pHeight = h, pColor = color, pSurface = surface, pXdgSurface = xdg, pPopup = popup})
  c_positionerDestroy positioner
  c_surfaceCommit surface

runDamage :: C -> [Int] -> IO ()
runDamage c args = do
  let (x, y, w, h, background, boxColor) = case args of
        (a : b : d : e : f : g : _) -> (a, b, d, e, f, g)
        _ -> error "runDamage: six numbers are needed"
  m <- readIORef (cMade c)
  userData <- userDataOf c
  buffer <- boxedBuffer c (mBufferWidth m) (mBufferHeight m) (fromIntegral background) (x, y, w, h) (fromIntegral boxColor) (mOpaque m)
  c_surfaceAttach (mSurface m) buffer 0 0
  c_surfaceDamageBuffer (mSurface m) (fromIntegral x) (fromIntegral y) (fromIntegral w) (fromIntegral h)
  callback <- c_surfaceFrame (mSurface m)
  _ <- c_callbackAddListener callback frameListener userData
  made c (\z -> z {mLastBuffer = buffer})
  c_surfaceCommit (mSurface m)
  -- The buffer which the new one has replaced is not needed any more
  when (mLastBuffer m /= nullPtr) $ c_bufferDestroy (mLastBuffer m)

runClose :: C -> IO ()
runClose c = do
  toplevel <- look c mToplevel
  when (toplevel /= nullPtr) $ dropWindow c

runDropSubsurface :: C -> IO ()
runDropSubsurface c = do
  m <- readIORef (cMade c)
  when (mSubsurface m /= nullPtr) $ do
    c_subsurfaceDestroy (mSubsurface m)
    c_surfaceDestroy (mSubSurface m)
    made c (\x -> x {mSubsurface = nullPtr, mSubSurface = nullPtr})

run :: C -> Command -> IO ()
run c (Command command args first second) = case command of
  0 -> runWindow c args first second
  1 -> runSubsurface c args
  2 -> runPopup c args
  3 -> runDamage c args
  4 -> runClose c
  5 -> runDropSubsurface c
  _ -> pure ()

-- The thread ------------------------------------------------------------------------------------

loop :: C -> IO ()
loop c = do
  -- The globals, then the capabilities of the seat which come with them. The
  -- compositor answers from the thread of the test, which is dispatching by now.
  _ <- c_roundtrip display
  _ <- c_roundtrip display
  allocaBytes (2 * #{size struct pollfd}) go
  where
    display = cDisplay c
    go fds = do
      quit <- readIORef (cQuit c)
      unless quit $ do
        -- Standard loop of a client which also waits on a file descriptor of its own
        let prepare = do
              r <- c_prepareRead display
              when (r /= 0) $ c_dispatchPending display >> prepare
            second = fds `plusPtr` #{size struct pollfd}
        prepare
        _ <- c_flush display
        fd <- c_getFd display
        pokeByteOff fds #{offset struct pollfd, fd} fd
        pokeByteOff fds #{offset struct pollfd, events} (#{const POLLIN} :: Int16)
        pokeByteOff second #{offset struct pollfd, fd} (cWake c)
        pokeByteOff second #{offset struct pollfd, events} (#{const POLLIN} :: Int16)
        ready <- c_poll fds 2 (-1)
        r0 <- peekByteOff fds #{offset struct pollfd, revents} :: IO Int16
        r1 <- peekByteOff second #{offset struct pollfd, revents} :: IO Int16
        if ready > 0 && r0 `div` #{const POLLIN} `mod` 2 == 1 then () <$ c_readEvents display else c_cancelRead display
        _ <- c_dispatchPending display
        when (ready > 0 && r1 `div` #{const POLLIN} `mod` 2 == 1) $ do
          alloca $ \count -> () <$ c_read (cWake c) (castPtr (count :: Ptr Word64)) 8
          drain
        go fds
    drain = do
      next <- modifyMVar (cQueue c) $ \queue -> pure $ case queue of
        [] -> ([], Nothing)
        (entry : rest) -> (rest, Just entry)
      forM_ next $ \entry -> guarded "command" (run c entry) >> drain

-- Interface for the test --------------------------------------------------------------------------

clientAt :: Ptr Client -> IO C
clientAt = deRefStablePtr . castPtrToStablePtr . castPtr

wakeUp :: C -> IO ()
wakeUp c = alloca $ \one -> poke one (1 :: Word64) >> () <$ c_write (cWake c) (castPtr one) 8

-- | Connects to the display with the name, and starts the thread of the client.
startClient :: String -> IO (Ptr Client)
startClient socket = do
  display <- withCString socket c_displayConnect
  when (display == nullPtr) $ ioError (userError ("could not connect to " ++ socket))
  wake <- c_eventfd 0 #{const EFD_CLOEXEC}
  self <- newIORef nullPtr
  c <- C display wake self <$> newIORef emptyMade <*> newMVar blank <*> newMVar [] <*> newIORef False <*> newEmptyMVar
  stable <- newStablePtr c
  let userData = castStablePtrToPtr stable
  writeIORef self userData
  registry <- c_getRegistry display
  _ <- c_registryAddListener registry registryListener userData
  -- The compositor of the test runs in another thread of the same process, so the
  -- round trips have to wait for it in the thread of the client, not here.
  _ <- forkIO (loop c `finally` putMVar (cDone c) ())
  pure (castPtr userData)

-- | Disconnects, which destroys everything which the client made.
stopClient :: Ptr Client -> IO ()
stopClient client = do
  c <- clientAt client
  writeIORef (cQuit c) True
  wakeUp c
  takeMVar (cDone c)
  c_displayDisconnect (cDisplay c)
  _ <- c_close (cWake c)
  freeStablePtr (castPtrToStablePtr (castPtr client))

post :: Ptr Client -> Int -> [Int] -> String -> String -> IO ()
post client command numbers first second = do
  c <- clientAt client
  -- Twelve numbers, and texts which fit in 63 bytes
  let entry = Command command (take 12 (numbers ++ repeat 0)) (take 63 first) (take 63 second)
  modifyMVar_ (cQueue c) (pure . (++ [entry]))
  wakeUp c

-- | A window of one color. The box which the client says is the window, inside of
-- its surface, is the geometry.
data WindowSpec = WindowSpec
  { windowAppId :: String,
    windowTitle :: String,
    -- | The size of the buffer in pixels
    windowSize :: (Int, Int),
    -- | The position and the size of the window in the surface
    windowGeometry :: (Int, Int, Int, Int),
    -- | The color as @0xAARRGGBB@
    windowColor :: Int,
    -- | Whether the format has no alpha (XRGB8888)
    windowOpaque :: Bool,
    -- | The scale of the buffer (@wl_surface.set_buffer_scale@): how many pixels of
    -- the buffer make one unit of the surface. The size of the buffer is still in
    -- pixels, so a window of 100 by 50 units at scale 2 has a buffer of 200 by 100.
    windowScale :: Int,
    -- | The size in units which the window is given with @wp_viewport@, whatever the size of
    -- its buffer is. Nothing for none.
    windowViewport :: Maybe (Int, Int)
  }

defaultWindow :: WindowSpec
defaultWindow =
  WindowSpec
    { windowAppId = "org.example.app",
      windowTitle = "Example",
      windowSize = (200, 100),
      windowGeometry = (10, 20, 150, 60),
      windowColor = 0xff112233,
      windowOpaque = False,
      windowScale = 1,
      windowViewport = Nothing
    }

-- | Creates a window. It gets its buffer once the compositor has configured it.
openWindow :: Ptr Client -> WindowSpec -> IO ()
openWindow client spec =
  post client 0 [bw, bh, gx, gy, gw, gh, windowColor spec, if windowOpaque spec then 1 else 0, windowScale spec, destinationWidth, destinationHeight] (windowAppId spec) (windowTitle spec)
  where
    (destinationWidth, destinationHeight) = fromMaybe (0, 0) (windowViewport spec)
    (bw, bh) = windowSize spec
    (gx, gy, gw, gh) = windowGeometry spec

-- | Puts a subsurface of one color on the window, at the position.
addSubsurface :: Ptr Client -> (Int, Int) -> (Int, Int) -> Int -> IO ()
addSubsurface client (x, y) (width, height) color = post client 1 [x, y, width, height, color] "" ""

-- | Opens a popup of one color: its anchor rectangle in the parent, its size, the
-- offset from the middle of the anchor, the color and whether the parent is the
-- first popup instead of the window.
openPopup :: Ptr Client -> (Int, Int, Int, Int) -> (Int, Int) -> (Int, Int) -> Int -> Bool -> IO ()
openPopup client (ax, ay, aw, ah) (width, height) (ox, oy) color ofPopup =
  post client 2 [ax, ay, aw, ah, width, height, ox, oy, color, if ofPopup then 1 else 0] "" ""

-- | Commits a new buffer of the same size, in one color with a box of another,
-- and says that the box is damaged.
damageWindow :: Ptr Client -> (Int, Int, Int, Int) -> Int -> Int -> IO ()
damageWindow client (x, y, width, height) background boxColor =
  post client 3 [x, y, width, height, background, boxColor] "" ""

-- | Destroys the window.
closeWindow :: Ptr Client -> IO ()
closeWindow client = post client 4 [] "" ""

-- | Destroys the subsurface which was added last.
dropSubsurface :: Ptr Client -> IO ()
dropSubsurface client = post client 5 [] "" ""

-- | What the client has heard.
data ClientState = ClientState
  { -- | The size of the last configure of the window
    stateConfigureSize :: (Int, Int),
    stateActivated :: Bool,
    stateCloseRequested :: Bool,
    statePointerEntered :: Bool,
    -- | The code of the last button and whether it was pressed
    stateButton :: (Int, Bool),
    stateAxisEvents :: Int,
    -- | The code of the last key and whether it was pressed
    stateKey :: (Int, Bool),
    stateKeyboardEntered :: Bool,
    stateConfigures :: Int,
    statePointerMotions :: Int,
    statePopupsConfigured :: Int,
    stateFrames :: Int,
    statePointer :: (Double, Double),
    stateAxisValue :: Double,
    -- | The modifiers which the keyboard says are held, as xkb has them (4 is Control)
    stateModifiers :: Int,
    -- | The scale which the output has told of, and the size in pixels of its current
    -- mode (0 by 0 before it has told), and how many times it has said that it is done
    stateOutputScale :: Int,
    stateOutputSize :: (Int, Int),
    stateOutputDone :: Int
  }
  deriving (Eq, Show)

clientState :: Ptr Client -> IO ClientState
clientState client = clientAt client >>= readMVar . cHeard
