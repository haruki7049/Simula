-- | Types keys into a Wayland compositor with @zwp_virtual_keyboard_v1@.
--
-- The tests run the game as a client of cage, which has no keyboard, and the keys which an input
-- method is to hear have to come from somewhere. This is a client of cage which makes a virtual
-- keyboard, gives it the @us@ keymap, and presses the keys it is told to, as a keyboard would.
-- It speaks the protocol itself, so it needs nothing but @xkbcli@ (of libxkbcommon), which makes
-- the keymap.
module Simula.E2E.VirtualKeyboard (typeWithVirtualKeyboard) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (foldM_, when)
import Data.Bits (complement, shiftL, shiftR, (.&.), (.|.))
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Char (toLower)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.List (stripPrefix)
import Data.Word (Word32)
import Foreign.Ptr (castPtr)
import GHC.Clock (getMonotonicTimeNSec)
import Network.Socket (Family (AF_UNIX), SockAddr (SockAddrUnix), Socket, SocketType (Stream), close, connect, defaultProtocol, encodeCmsg, socket)
import Network.Socket.Address (SocketAddress (..), sendBufMsg)
import Network.Socket.ByteString (recv, sendAll)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hFlush)
import System.Posix.IO (closeFd, handleToFd)
import System.Posix.Temp (mkstemp)
import System.Posix.Types (Fd)
import System.Process (readProcessWithExitCode)

-- | Connects to the compositor at the path of its socket, makes the keyboard, and presses the
-- keys. A key is a name (@h@, @enter@, @space@), or modifiers and a name joined with plus signs
-- (@ctrl+shift+space@), which are pressed in turn and let go of in the opposite order.
-- @sleep:2@ waits for two seconds.
typeWithVirtualKeyboard :: FilePath -> [String] -> IO ()
typeWithVirtualKeyboard path combinations =
  bracket (connectTo path) (close . wireSocket) $ \wire -> do
    makeKeyboard wire
    typist <- newTypist wire
    -- The compositor takes the keyboard in before the first key
    threadDelay 500000
    mapM_ (step typist) combinations
    -- What the compositor has not read yet is lost with the connection
    threadDelay 500000
  where
    step typist combination = case stripPrefix "sleep:" combination of
      Just seconds -> threadDelay (round ((read seconds :: Double) * 1000000))
      Nothing -> press typist combination

-- | The codes of Linux (linux/input-event-codes.h) of the keys which the tests press.
keyCodes :: [(String, Word32)]
keyCodes =
  zip (map pure "1234567890") [2 .. 11]
    ++ zip (map pure "qwertyuiop") [16 .. 25]
    ++ zip (map pure "asdfghjkl") [30 .. 38]
    ++ zip (map pure "zxcvbnm") [44 .. 50]
    ++ [("esc", 1), ("enter", 28), ("space", 57)]

-- | The keys which are held while another is pressed, and the bit which each sets in the modifiers.
modifierKeys :: [(String, (Word32, Word32))]
modifierKeys = [("shift", (42, 1)), ("ctrl", (29, 4)), ("alt", (56, 8)), ("super", (125, 64))]

-- | The wire of Wayland: messages are an object, a size with an opcode, and arguments.
data Wire = Wire
  { wireSocket :: Socket,
    -- | What has come from the compositor and has not been read as a message yet
    pending :: IORef ByteString.ByteString
  }

connectTo :: FilePath -> IO Wire
connectTo path = do
  sock <- socket AF_UNIX Stream defaultProtocol
  connect sock (SockAddrUnix path)
  Wire sock <$> newIORef ByteString.empty

-- | No address: the socket is connected, and a stream of Unix refuses to be given one.
data Connected = Connected

instance SocketAddress Connected where
  sizeOfSocketAddress _ = 0
  peekSocketAddress _ = pure Connected
  pokeSocketAddress _ _ = pure ()

-- | The bytes of a message to the object, with the opcode and the arguments.
message :: Word32 -> Word32 -> Builder.Builder -> ByteString.ByteString
message object opcode payload =
  let body = Lazy.toStrict (Builder.toLazyByteString payload)
      header = ((8 + fromIntegral (ByteString.length body)) `shiftL` 16) .|. opcode
   in Lazy.toStrict (Builder.toLazyByteString (Builder.word32LE object <> Builder.word32LE header)) <> body

send :: Wire -> Word32 -> Word32 -> Builder.Builder -> IO ()
send wire object opcode payload = sendAll (wireSocket wire) (message object opcode payload)

-- | Sends the message with the file descriptor beside it.
sendWithFd :: Wire -> Word32 -> Word32 -> Builder.Builder -> Fd -> IO ()
sendWithFd wire object opcode payload fd = do
  let bytes = message object opcode payload
  sent <- unsafeUseAsCStringLen bytes $ \(pointer, size) ->
    sendBufMsg (wireSocket wire) Connected [(castPtr pointer, size)] [encodeCmsg [fd]] mempty
  -- The descriptor goes with the first byte; the rest, if any, is sent as it is
  when (sent < ByteString.length bytes) $ sendAll (wireSocket wire) (ByteString.drop sent bytes)

uint :: Word32 -> Builder.Builder
uint = Builder.word32LE

-- | A string argument of the protocol: its length, itself, a zero, and padding to four bytes.
string :: String -> Builder.Builder
string text =
  let bytes = Char8.pack text <> ByteString.singleton 0
      padding = negate (ByteString.length bytes) `mod` 4
   in uint (fromIntegral (ByteString.length bytes)) <> Builder.byteString bytes <> Builder.byteString (ByteString.replicate padding 0)

-- | The next message of the compositor: its object, its opcode and its arguments; Nothing when
-- the connection is closed.
nextEvent :: Wire -> IO (Maybe (Word32, Word32, ByteString.ByteString))
nextEvent wire = do
  buffered <- readIORef (pending wire)
  let size = fromIntegral (word32At 4 buffered `shiftR` 16)
  if ByteString.length buffered >= 8 && ByteString.length buffered >= size
    then do
      writeIORef (pending wire) (ByteString.drop size buffered)
      pure (Just (word32At 0 buffered, word32At 4 buffered .&. 0xffff, ByteString.take (size - 8) (ByteString.drop 8 buffered)))
    else do
      received <- recv (wireSocket wire) 65536
      if ByteString.null received
        then pure Nothing
        else atomicModifyIORef' (pending wire) (\old -> (old <> received, ())) >> nextEvent wire

-- | The little-endian number at the offset of the bytes, or 0 if they are too short.
word32At :: Int -> ByteString.ByteString -> Word32
word32At offset bytes
  | ByteString.length bytes < offset + 4 = 0
  | otherwise = foldr (\i n -> (n `shiftL` 8) .|. fromIntegral (ByteString.index bytes (offset + i))) 0 [0 .. 3]

display, registry, callback, seat, manager, keyboard :: Word32
display = 1
registry = 2
callback = 3
seat = 4
manager = 5
keyboard = 6

-- | Asks for the globals of the compositor, and returns the names which it gave them.
findGlobals :: Wire -> IO [(String, Word32)]
findGlobals wire = do
  send wire display 1 (uint registry) -- get_registry
  send wire display 0 (uint callback) -- sync
  let go found = do
        event <- nextEvent wire
        case event of
          Nothing -> pure found
          Just (object, opcode, body)
            -- global
            | object == registry && opcode == 0 -> do
                let name = word32At 0 body
                    size = fromIntegral (word32At 4 body)
                go ((Char8.unpack (ByteString.take (size - 1) (ByteString.drop 8 body)), name) : found)
            -- done
            | object == callback -> pure found
            | otherwise -> go found
  go []

bind :: Wire -> Word32 -> String -> Word32 -> IO ()
bind wire name interface newId = send wire registry 0 (uint name <> string interface <> uint 1 <> uint newId)

-- | Makes the virtual keyboard, and gives it the keymap of the @us@ layout.
makeKeyboard :: Wire -> IO ()
makeKeyboard wire = do
  found <- findGlobals wire
  let named interface = maybe (fail ("the compositor has no " ++ interface)) pure (lookup interface found)
  seatName <- named "wl_seat"
  managerName <- named "zwp_virtual_keyboard_manager_v1"
  bind wire seatName "wl_seat" seat
  bind wire managerName "zwp_virtual_keyboard_manager_v1" manager
  send wire manager 0 (uint seat <> uint keyboard) -- create_virtual_keyboard
  (code, compiled, err) <- readProcessWithExitCode "xkbcli" ["compile-keymap", "--layout", "us"] ""
  when (code /= ExitSuccess) $ fail ("xkbcli compile-keymap failed: " ++ err)
  let keymap = Char8.pack compiled <> ByteString.singleton 0
  -- The keymap is a file which is already gone from its directory when it is handed over
  temporary <- getTemporaryDirectory
  (file, handle) <- mkstemp (temporary </> "keymap")
  ByteString.hPut handle keymap
  hFlush handle
  removeFile file
  fd <- handleToFd handle
  -- keymap: the format (xkb_v1), the file and its size
  sendWithFd wire keyboard 0 (uint 1 <> uint (fromIntegral (ByteString.length keymap))) fd
  closeFd fd

-- | What presses the keys, and the time of the last one.
data Typist = Typist Wire (IORef Word32)

newTypist :: Wire -> IO Typist
newTypist wire = do
  now <- getMonotonicTimeNSec
  Typist wire <$> newIORef (fromIntegral ((now `div` 1000000) .&. 0xffffffff))

key :: Typist -> Word32 -> Word32 -> IO ()
key (Typist wire clock) code state = do
  time <- atomicModifyIORef' clock (\t -> let t' = t + 20 in (t', t'))
  send wire keyboard 1 (uint time <> uint code <> uint state)
  threadDelay 50000

modifiers :: Typist -> Word32 -> IO ()
modifiers (Typist wire _) mask = do
  send wire keyboard 2 (uint mask <> uint 0 <> uint 0 <> uint 0)
  threadDelay 20000

-- | Presses the modifiers, taps the key, and lets go of the modifiers.
press :: Typist -> String -> IO ()
press typist combination = do
  let parts = splitOn '+' (map toLower combination)
      held = init parts
      name = last parts
      modifier m = maybe (fail ("no such modifier: " ++ m)) pure (lookup m modifierKeys)
  code <- maybe (fail ("no such key: " ++ name)) pure (lookup name keyCodes)
  heldKeys <- mapM modifier held
  foldM_ (\mask (modifierCode, bit) -> key typist modifierCode pressed >> modifiers typist (mask .|. bit) >> pure (mask .|. bit)) 0 heldKeys
  key typist code pressed
  key typist code released
  let mask0 = foldr ((.|.) . snd) 0 heldKeys
  foldM_ (\mask (modifierCode, bit) -> key typist modifierCode released >> modifiers typist (mask .&. complement bit) >> pure (mask .&. complement bit)) mask0 (reverse heldKeys)
  threadDelay 100000
  where
    pressed = 1
    released = 0
    splitOn c text = case break (== c) text of
      (part, []) -> [part]
      (part, _ : rest) -> part : splitOn c rest
