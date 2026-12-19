module WaylandSpec (spec) where

import Control.Monad ((>=>))
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import Test.Hspec (Spec, describe, it, shouldReturn)
import Wlroots.Wayland
  ( Signal,
    emitSignal,
    freeSignal,
    listen,
    newSignal,
    unlisten,
  )

spec :: Spec
spec = describe "Wlroots.Wayland" $ do
  it "calls a listener every time the signal is emitted, until it is removed" $ do
    signal <- newSignal
    calls <- newIORef (0 :: Int)
    listener <- listen signal (\_ -> modifyIORef' calls (+ 1))
    emitSignal signal nullPtr
    emitSignal signal nullPtr
    unlisten listener
    emitSignal signal nullPtr
    freeSignal signal
    readIORef calls `shouldReturn` 2

  it "allows a listener to remove itself" $ do
    signal <- newSignal
    calls <- newIORef (0 :: Int)
    listener <- newIORef Nothing
    registered <- listen signal $ \_ -> do
      modifyIORef' calls (+ 1)
      readIORef listener >>= mapM_ unlisten
    modifyIORef' listener (const (Just registered))
    emitSignal signal nullPtr
    emitSignal signal nullPtr
    freeSignal signal
    readIORef calls `shouldReturn` 1

  it "survives an exception in a listener" $ do
    signal <- newSignal
    calls <- newIORef (0 :: Int)
    first <- listen signal (\_ -> ioError (userError "expected failure"))
    second <- listen signal (\_ -> modifyIORef' calls (+ 1))
    emitSignal signal nullPtr
    unlisten first
    unlisten second
    freeSignal signal
    readIORef calls `shouldReturn` 1

  it "hands the listener the data of a signal with the type of the signal" $ do
    signal <- newSignal :: IO (Ptr (Signal CInt))
    received <- newIORef Nothing
    listener <- listen signal (peek >=> writeIORef received . Just)
    with 42 (emitSignal signal)
    unlisten listener
    freeSignal signal
    readIORef received `shouldReturn` Just 42
