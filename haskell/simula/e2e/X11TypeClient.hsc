{-# LANGUAGE CApiFFI #-}

-- | A client for the end-to-end tests of the popups of X11 windows. It opens a window which the window
-- manager manages (not override_redirect) with the type which the first argument names ("popup" for
-- _NET_WM_WINDOW_TYPE_POPUP_MENU, "tooltip", "dialog" or "normal"), and stays. Its class is "typeclient".
--
-- It is built by the test (see e2e/Main.hs) with hsc2hs and ghc, with the libraries of xcb; nothing
-- else uses it.
module Main (main) where

#include <xcb/xcb.h>

import Control.Monad (forever, when)
import Data.Word (Word16, Word32)
import Foreign.C.String (CString, withCStringLen)
import Foreign.C.Types (CInt (..), CUChar (..))
import Foreign.Marshal.Alloc (free)
import Foreign.Marshal.Array (withArray)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import Foreign.Storable (peekByteOff)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)

type P = Ptr ()

foreign import capi unsafe "xcb/xcb.h xcb_connect" c_connect :: CString -> Ptr CInt -> IO P
foreign import capi unsafe "xcb/xcb.h xcb_connection_has_error" c_hasError :: P -> IO CInt
foreign import capi unsafe "xcb/xcb.h xcb_get_setup" c_getSetup :: P -> IO P
foreign import capi unsafe "xcb/xcb.h xcb_setup_vendor_length" c_vendorLength :: P -> IO CInt
foreign import capi unsafe "xcb/xcb.h xcb_setup_pixmap_formats_length" c_formatsLength :: P -> IO CInt
foreign import capi unsafe "xcb/xcb.h xcb_generate_id" c_generateId :: P -> IO Word32
foreign import capi unsafe "xcb/xcb.h xcb_create_window" c_createWindow :: P -> CUChar -> Word32 -> Word32 -> Int -> Int -> Int -> Int -> Int -> Int -> Word32 -> Word32 -> Ptr Word32 -> IO ()
foreign import capi unsafe "xcb/xcb.h xcb_change_property" c_changeProperty :: P -> CUChar -> Word32 -> Word32 -> Word32 -> CUChar -> Word32 -> P -> IO ()
foreign import capi unsafe "xcb/xcb.h xcb_map_window" c_mapWindow :: P -> Word32 -> IO ()
foreign import capi unsafe "xcb/xcb.h xcb_flush" c_flush :: P -> IO CInt
-- A request gives a cookie, which is a struct of one unsigned integer, and the reply takes it back
-- the same way. capi cannot import a function which has a struct for its type, and on the ABIs of
-- Linux (x86-64, AArch64) a struct of one unsigned integer is passed and returned as the integer
-- itself, so these two are imported as ccall with the integer.
foreign import ccall unsafe "xcb_intern_atom" c_internAtom :: P -> CUChar -> Word16 -> CString -> IO Word32
foreign import ccall unsafe "xcb_intern_atom_reply" c_internAtomReply :: P -> Word32 -> P -> IO P
-- Waits for an event, so it can wait for ever
foreign import capi safe "xcb/xcb.h xcb_wait_for_event" c_waitForEvent :: P -> IO P

-- | The screen which xcb_setup_roots_iterator gives: it follows the vendor, which is padded to a
-- multiple of four bytes (XCB_TYPE_PAD for a type of more than four bytes), and the formats. (That function returns a struct, which cannot be imported.)
firstScreen :: P -> IO P
firstScreen setup = do
  vendor <- fromIntegral <$> c_vendorLength setup
  formats <- fromIntegral <$> c_formatsLength setup
  let padded = vendor + negate vendor `mod` (4 :: Int)
  pure (setup `plusPtr` (#{size xcb_setup_t} + padded + formats * #{size xcb_format_t}))

atom :: P -> String -> IO Word32
atom connection name = withCStringLen name $ \(bytes, len) -> do
  cookie <- c_internAtom connection 0 (fromIntegral len) bytes
  reply <- c_internAtomReply connection cookie nullPtr
  if reply == nullPtr
    then pure #{const XCB_ATOM_NONE}
    else do
      found <- peekByteOff reply #{offset xcb_intern_atom_reply_t, atom}
      free reply
      pure found

main :: IO ()
main = do
  arguments <- getArgs
  let kind = case arguments of
        (first : _) -> first
        [] -> "normal"
      typeName = case kind of
        "popup" -> "_NET_WM_WINDOW_TYPE_POPUP_MENU"
        "tooltip" -> "_NET_WM_WINDOW_TYPE_TOOLTIP"
        "dialog" -> "_NET_WM_WINDOW_TYPE_DIALOG"
        _ -> "_NET_WM_WINDOW_TYPE_NORMAL"
  connection <- c_connect nullPtr nullPtr
  failed <- c_hasError connection
  when (failed /= 0) $ exitWith (ExitFailure 1)
  setup <- c_getSetup connection
  screen <- firstScreen setup
  root <- peekByteOff screen #{offset xcb_screen_t, root} :: IO Word32
  visual <- peekByteOff screen #{offset xcb_screen_t, root_visual} :: IO Word32
  window <- c_generateId connection
  withArray [0xffffff, #{const XCB_EVENT_MASK_EXPOSURE}] $ \values ->
    c_createWindow connection #{const XCB_COPY_FROM_PARENT} window root 60 40 120 80 0 #{const XCB_WINDOW_CLASS_INPUT_OUTPUT} visual (#{const XCB_CW_BACK_PIXEL} + #{const XCB_CW_EVENT_MASK}) values
  typeAtom <- atom connection typeName
  windowType <- atom connection "_NET_WM_WINDOW_TYPE"
  withArray [typeAtom] $ \value -> c_changeProperty connection #{const XCB_PROP_MODE_REPLACE} window windowType #{const XCB_ATOM_ATOM} 32 1 (castPtr value)
  withCStringLen "typeclient\0typeclient\0" $ \(bytes, _) -> c_changeProperty connection #{const XCB_PROP_MODE_REPLACE} window #{const XCB_ATOM_WM_CLASS} #{const XCB_ATOM_STRING} 8 22 (castPtr bytes)
  withCStringLen "typeclient" $ \(bytes, _) -> c_changeProperty connection #{const XCB_PROP_MODE_REPLACE} window #{const XCB_ATOM_WM_NAME} #{const XCB_ATOM_STRING} 8 10 (castPtr bytes)
  c_mapWindow connection window
  _ <- c_flush connection
  forever $ do
    event <- c_waitForEvent connection
    -- A null event is the end of the connection
    if event == nullPtr then exitWith ExitSuccess else free event
