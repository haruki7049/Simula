-- | What the compositor holds of the clipboard, and what it decides of it, apart from what it
-- does (see "Simula.Wayland.Selection"): a copy of a client is carried to the clipboard of the
-- PC, and a copy of the PC is offered to the clients, and neither is carried back to where it
-- came from.
module Simula.Wayland.Clipboard
  ( Clipboard (..),
    emptyClipboard,
    copyLimit,
    hostLookInterval,
    fits,
    finishCopy,
    hostLookDue,
    hostCopy,
  )
where

import Data.ByteString qualified as B
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word32)
import Foreign.C.Types (CInt)

-- | What changes of the clipboard while the compositor runs.
data Clipboard = Clipboard
  { -- | The text which a client is writing for a copy which is on its way to the PC: the pipe
    -- it is read from, and what has been read, the last chunk first
    copying :: Maybe (CInt, [B.ByteString]),
    -- | The text which the PC and the clients have in common since the last copy of either, so
    -- that a copy is not carried back to where it came from
    sharedText :: Text,
    -- | Milliseconds of the clock at which the clipboard of the PC is looked at next
    nextHostLook :: Word32
  }
  deriving (Eq, Show)

-- | No copy is on its way, the clients and the PC have no text in common, and the clipboard of the
-- PC is looked at at once.
emptyClipboard :: Clipboard
emptyClipboard = Clipboard Nothing T.empty 0

-- | The most of a copy which is carried between the clients and the PC, in bytes.
copyLimit :: Int
copyLimit = 4 * 1024 * 1024

-- | How often, in milliseconds, the clipboard of the PC is looked at for a new copy.
hostLookInterval :: Word32
hostLookInterval = 250

-- | Whether a copy of that many bytes in all is not larger than the most which is carried.
fits :: Int -> Bool
fits size = size <= copyLimit

-- | The text of a copy which has been read, given as its chunks, the last first. Nothing if it
-- is not text (UTF-8), or has none.
finishCopy :: [B.ByteString] -> Maybe Text
finishCopy chunks = case decodeUtf8' (B.concat (reverse chunks)) of
  Right text | not (T.null text) -> Just text
  _ -> Nothing

-- | Whether the clipboard of the PC is to be looked at now, given the milliseconds of the clock:
-- if it is, what the clipboard becomes, which has the next look in its place.
hostLookDue :: Word32 -> Clipboard -> Maybe Clipboard
hostLookDue now clipboard
  | now >= nextHostLook clipboard = Just clipboard {nextHostLook = now + hostLookInterval}
  | otherwise = Nothing

-- | Whether the text which the clipboard of the PC has is a copy which the clients do not have yet,
-- and is to be offered to them: if it is, what the clipboard becomes, which has it as the text in
-- common.
hostCopy :: Text -> Clipboard -> Maybe Clipboard
hostCopy text clipboard
  | not (T.null text) && text /= sharedText clipboard = Just clipboard {sharedText = text}
  | otherwise = Nothing
