-- | Copying and pasting with the clients of wl-clipboard.
module Simula.E2E.Clipboard
  ( copy,
    paste,
    roundTrip,
    eventuallyPastes,
    eventuallyCarried,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Simula.E2E.Game (Simula, clientEnvironment, seconds)
import System.Exit (ExitCode (..))
import System.IO (IOMode (..), hClose, hPutStr, openFile)
import System.Process
  ( CreateProcess (env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    createProcess,
    proc,
    readCreateProcessWithExitCode,
    waitForProcess,
  )
import System.Timeout (timeout)
import Test.Hspec (Expectation, expectationFailure, shouldBe)

-- | Copies the text with the program of the clipboard, as a client does. It keeps the copy
-- itself, in the background, until another one replaces it.
copy :: Simula -> String -> IO ()
copy simula text = do
  environment <- clientEnvironment simula
  -- wl-copy keeps the descriptors it is given, so they must be open (NoStream closes them)
  nowhere <- openFile "/dev/null" ReadWriteMode
  (Just input, _, _, handle) <-
    createProcess (proc "wl-copy" []) {env = Just environment, std_in = CreatePipe, std_out = UseHandle nowhere, std_err = UseHandle nowhere}
  hPutStr input text
  hClose input
  finished <- timeout (10 * seconds) (waitForProcess handle)
  finished `shouldBe` Just ExitSuccess

-- | Pastes with the program of the clipboard, and gives what it printed.
paste :: Simula -> IO String
paste simula = do
  environment <- clientEnvironment simula
  result <- timeout (10 * seconds) (readCreateProcessWithExitCode (proc "wl-paste" ["--no-newline"]) {env = Just environment} "")
  case result of
    Just (ExitSuccess, out, _) -> pure out
    Just (code, _, err) -> expectationFailure ("wl-paste failed: " ++ show code ++ " " ++ err) >> pure ""
    Nothing -> expectationFailure "wl-paste did not finish in 10 seconds" >> pure ""

roundTrip :: Simula -> String -> Expectation
roundTrip simula text = do
  copy simula text
  paste simula >>= (`shouldBe` text)

-- | Pastes until what comes is the text, for at most ten seconds: a copy takes a moment to
-- cross from one side to the other.
eventuallyPastes :: IO String -> String -> Expectation
eventuallyPastes pasteNow expected = go (12 :: Int)
  where
    go left = do
      -- A paste which fails is tried again, too; the last one is the one which tells
      got <- try pasteNow :: IO (Either SomeException String)
      case got of
        Right text | text == expected -> pure ()
        _ | left > 0 -> threadDelay 250000 >> go (left - 1)
        Right text -> text `shouldBe` expected
        Left failure -> expectationFailure (show failure)

-- | Copies, and pastes until what comes is the text; if it does not come, copies again, a few
-- times. The window manager takes a copy of an X11 client only while a window of an X11 client
-- has the focus, which a window which has only just been shown does not have at once, and a
-- copy which was refused is not offered again.
eventuallyCarried :: IO () -> IO String -> String -> Expectation
eventuallyCarried copyNow pasteNow expected = go (5 :: Int)
  where
    go rounds = do
      copyNow
      got <- try (eventuallyPastes pasteNow expected) :: IO (Either SomeException ())
      case got of
        Right () -> pure ()
        Left failure
          | rounds > 1 -> go (rounds - 1)
          | otherwise -> expectationFailure ("the copy did not arrive: " ++ show failure)
