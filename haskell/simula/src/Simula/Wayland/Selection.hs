-- | The copies of the clients, which are carried to the clipboard of the PC, and the copies of the PC,
-- which are offered to the clients. What is decided is in "Simula.Wayland.Clipboard".
module Simula.Wayland.Selection
  ( copied,
    carryClipboard,
  )
where

import Control.Monad (forM_, unless, when)
import Data.ByteString qualified as B
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, castPtr)
import Godot.Classes.D (displayServerClipboardGet, displayServerClipboardHas, displayServerClipboardSet, displayServerSingleton)
import Godot.Core (GodotM, MonadIO (..))
import Simula.Wayland.Clipboard (Clipboard (..), finishCopy, fits, hostCopy, hostLookDue)
import Simula.Wayland.Types (Server (..), State (..), readState, say)
import UnliftIO.IORef (modifyIORef', readIORef, writeIORef)
import Wlroots.Seat
  ( ReadResult (ReadDone, ReadFailed, ReadSome, ReadWaiting),
    SelectionRequest,
    selectionClose,
    selectionObey,
    selectionOfferText,
    selectionReadChunk,
    selectionReadText,
  )

readClipboard :: Server -> GodotM Clipboard
readClipboard = readIORef . clipboard

writeClipboard :: Server -> Clipboard -> GodotM ()
writeClipboard w = writeIORef (clipboard w)

modifyClipboard :: Server -> (Clipboard -> Clipboard) -> GodotM ()
modifyClipboard w = modifyIORef' (clipboard w)

-- | A client copied: what it offers is what every client pastes from now on, and its text
-- (if it has any) is also carried to the clipboard of the PC.
copied :: Server -> Ptr SelectionRequest -> GodotM ()
copied w request = do
  selectionObey (seat w) request
  readNow <- copying <$> readClipboard w
  forM_ readNow (selectionClose . fst)
  fd <- selectionReadText request
  modifyClipboard w (\c -> c {copying = fmap (,[]) fd})

-- | Carries the text of a copy of a client to the PC once it has been written, and a copy of
-- the PC to the clients, which the next frames do bit by bit.
carryClipboard :: Server -> GodotM ()
carryClipboard w = do
  pending <- copying <$> readClipboard w
  case pending of
    Just (fd, chunks) -> readCopy w fd chunks
    -- A copy of a client which is on its way is not to be overwritten by an older one of the PC
    Nothing -> lookAtHost w

readCopy :: Server -> CInt -> [B.ByteString] -> GodotM ()
readCopy w fd chunks = do
  result <- liftIO $ allocaBytes 65536 $ \buffer ->
    let go acc size = do
          chunk <- selectionReadChunk fd buffer 65536
          case chunk of
            ReadSome n -> do
              bytes <- B.packCStringLen (castPtr buffer, n)
              if not (fits (size + n)) then pure (Left Nothing) else go (bytes : acc) (size + n)
            ReadWaiting -> pure (Left (Just acc))
            ReadDone -> pure (Right acc)
            ReadFailed -> pure (Left Nothing)
     in go chunks (sum (map B.length chunks))
  case result of
    Left (Just acc) -> modifyClipboard w (\c -> c {copying = Just (fd, acc)})
    Left Nothing -> do
      selectionClose fd
      modifyClipboard w (\c -> c {copying = Nothing})
      say "[CLIPBOARD] A copy of a client could not be read, or is too large; the PC does not get it"
    Right acc -> do
      selectionClose fd
      modifyClipboard w (\c -> c {copying = Nothing})
      forM_ (finishCopy acc) $ \text -> do
        modifyClipboard w (\c -> c {sharedText = text})
        server <- displayServerSingleton
        displayServerClipboardSet server (T.unpack text)

-- | Looks at the clipboard of the PC every so often, and when it has text which the clients
-- do not have, offers it to them.
lookAtHost :: Server -> GodotM ()
lookAtHost w = do
  now <- clock <$> readState w
  before <- readClipboard w
  forM_ (hostLookDue now before) $ \looking -> do
    writeClipboard w looking
    server <- displayServerSingleton
    has <- displayServerClipboardHas server
    when has $ do
      text <- T.pack <$> displayServerClipboardGet server
      forM_ (hostCopy text looking) $ \offered -> do
        writeClipboard w offered
        let bytes = encodeUtf8 text
        worked <- liftIO (unsafeUseAsCStringLen bytes (selectionOfferText (seat w)))
        unless worked $ say "[CLIPBOARD] The copy of the PC could not be offered to the clients"
