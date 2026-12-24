module Simula.Wayland.ClipboardSpec (spec) where

import Data.ByteString qualified as B
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Simula.Wayland.Clipboard
  ( Clipboard (..),
    copyLimit,
    emptyClipboard,
    finishCopy,
    fits,
    hostCopy,
    hostLookDue,
    hostLookInterval,
  )
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "emptyClipboard" $
    it "has no copy on its way and no text in common, and is to be looked at at once" $ do
      copying emptyClipboard `shouldBe` Nothing
      sharedText emptyClipboard `shouldBe` T.empty
      hostLookDue 0 emptyClipboard `shouldBe` Just emptyClipboard {nextHostLook = hostLookInterval}

  describe "fits" $
    it "takes a copy up to the limit and no more" $ do
      fits copyLimit `shouldBe` True
      fits (copyLimit + 1) `shouldBe` False
      fits 0 `shouldBe` True

  describe "finishCopy" $ do
    it "puts the chunks together, the last first as they are kept" $
      finishCopy [encodeUtf8 (T.pack "world"), encodeUtf8 (T.pack "hello, ")] `shouldBe` Just (T.pack "hello, world")
    it "keeps characters which are not ASCII, also when a chunk ends in the middle of one" $ do
      let bytes = encodeUtf8 (T.pack "日本語")
          (front, back) = B.splitAt 4 bytes
      finishCopy [back, front] `shouldBe` Just (T.pack "日本語")
    it "gives nothing for a copy which has no text" $ do
      finishCopy [] `shouldBe` Nothing
      finishCopy [B.empty] `shouldBe` Nothing
    it "gives nothing for bytes which are not UTF-8" $
      finishCopy [B.pack [0xff, 0xfe]] `shouldBe` Nothing

  describe "hostLookDue" $ do
    let looking = emptyClipboard {nextHostLook = 1000, sharedText = T.pack "kept"}
    it "waits until its time" $
      hostLookDue 999 looking `shouldBe` Nothing
    it "looks at its time, and takes the next look the interval later" $
      hostLookDue 1000 looking `shouldBe` Just looking {nextHostLook = 1000 + hostLookInterval}
    it "looks late too, counting the next from now" $
      hostLookDue 1600 looking `shouldBe` Just looking {nextHostLook = 1600 + hostLookInterval}

  describe "hostCopy" $ do
    let shared = emptyClipboard {sharedText = T.pack "same", nextHostLook = 7}
    it "offers a text which the clients do not have, and makes it the text in common" $
      hostCopy (T.pack "new") shared `shouldBe` Just shared {sharedText = T.pack "new"}
    it "does not offer the text which the clients have already" $
      hostCopy (T.pack "same") shared `shouldBe` Nothing
    it "does not offer an empty text" $
      hostCopy T.empty shared `shouldBe` Nothing
