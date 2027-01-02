-- | The X server of Simula (Xwayland) and its clients.
module Simula.E2E.X11
  ( missingX11,
    x11Display,
    withX11Client,
    withX11Program,
    withX11Server,
    x11Windows,
    eventuallyX11Windows,
    x11Copy,
    x11Paste,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (void)
import Data.List (isInfixOf, isPrefixOf, tails)
import Simula.E2E.Game (Simula, clientEnvironment, eventuallyLogged, logOf, seconds)
import System.Directory (findExecutable)
import System.Exit (ExitCode (..))
import System.IO (IOMode (..), hClose, hPutStr, hSetEncoding, openFile, utf8)
import System.Process
  ( CreateProcess (env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    createProcess,
    proc,
    readCreateProcessWithExitCode,
    terminateProcess,
    waitForProcess,
  )
import System.Timeout (timeout)
import Test.Hspec (Expectation, expectationFailure, shouldBe)

-- | What the tests of the X11 clients lack besides what the others do, if the others have all.
missingX11 :: Maybe String -> IO (Maybe String)
missingX11 _ = do
  tools <- mapM (\tool -> (,) tool <$> findExecutable tool) ["Xwayland", "xmessage", "xclip", "xwininfo"]
  pure $ case [tool | (tool, Nothing) <- tools] of
    [] -> Nothing
    absent -> Just ("not found: " ++ unwords absent ++ " (enter the development shell)")

-- | The display of the X server of Simula, as its log tells it (@:1@).
x11Display :: Simula -> IO String
x11Display simula = do
  eventuallyLogged simula "X11 clients are served on DISPLAY="
  contents <- logOf simula
  case [takeWhile (`notElem` ";\n") (drop (length marker) rest) | line <- lines contents, rest <- take 1 (filter (marker `isPrefixOf`) (tails line))] of
    (display : _) -> pure display
    [] -> expectationFailure "the log does not say the display of the X server" >> pure ""
  where
    marker = "DISPLAY="

-- | Runs the action while an X11 client is connected to the X server of Simula, and stops
-- the client after it. @xmessage@ shows a window with a text, and stays.
withX11Client :: Simula -> String -> IO a -> IO a
withX11Client simula display = withX11Program simula display "xmessage" ["hello from X11"]

-- | The same with any program, which is stopped after the action.
withX11Program :: Simula -> String -> FilePath -> [String] -> IO a -> IO a
withX11Program simula display program arguments action = do
  environment <- clientEnvironment simula
  nowhere <- openFile "/dev/null" ReadWriteMode
  bracket
    (createProcess (proc program arguments) {env = Just (("DISPLAY", display) : filter ((/= "DISPLAY") . fst) environment), std_in = UseHandle nowhere, std_out = UseHandle nowhere, std_err = UseHandle nowhere})
    (\(_, _, _, handle) -> terminateProcess handle >> void (waitForProcess handle))
    (const action)

-- | Runs the action once the X server of Simula is running, which a client has to start.
withX11Server :: Simula -> String -> IO a -> IO a
withX11Server simula display action =
  withX11Client simula display (eventuallyLogged simula "[XWAYLAND] The X server is running" >> action)

-- | The windows which the X server of Simula has, with their sizes, as @xwininfo@ lists them.
x11Windows :: Simula -> String -> IO String
x11Windows simula display = do
  environment <- x11Environment simula display
  result <- timeout (10 * seconds) (readCreateProcessWithExitCode (proc "xwininfo" ["-root", "-tree"]) {env = Just environment} "")
  pure $ case result of
    Just (ExitSuccess, out, _) -> out
    _ -> ""

-- | Waits until the text is in the list of the windows of the X server.
eventuallyX11Windows :: Simula -> String -> String -> Expectation
eventuallyX11Windows simula display needle = go (50 :: Int)
  where
    go n = do
      tree <- x11Windows simula display
      if needle `isInfixOf` tree
        then pure ()
        else
          if n == 0
            then expectationFailure ("the windows of the X server are not as expected (" ++ show needle ++ " is missing):\n" ++ tree)
            else threadDelay (200 * 1000) >> go (n - 1)

-- | The environment of an X11 client of the X server of Simula.
x11Environment :: Simula -> String -> IO [(String, String)]
x11Environment simula display = do
  environment <- clientEnvironment simula
  pure (("DISPLAY", display) : filter ((/= "DISPLAY") . fst) environment)

-- | Copies the text with @xclip@, as an X11 client does. It stays in the background, which
-- owns the selection, until another copy replaces it.
x11Copy :: Simula -> String -> String -> IO ()
x11Copy simula display text = do
  environment <- x11Environment simula display
  nowhere <- openFile "/dev/null" ReadWriteMode
  (Just input, _, _, handle) <-
    createProcess (proc "xclip" ["-selection", "clipboard", "-in", "-target", "UTF8_STRING"]) {env = Just environment, std_in = CreatePipe, std_out = UseHandle nowhere, std_err = UseHandle nowhere}
  hSetEncoding input utf8
  hPutStr input text
  hClose input
  finished <- timeout (10 * seconds) (waitForProcess handle)
  finished `shouldBe` Just ExitSuccess

-- | Pastes with @xclip@, and gives what it printed.
x11Paste :: Simula -> String -> IO String
x11Paste simula display = do
  environment <- x11Environment simula display
  result <- timeout (10 * seconds) (readCreateProcessWithExitCode (proc "xclip" ["-selection", "clipboard", "-out", "-target", "UTF8_STRING"]) {env = Just environment} "")
  case result of
    Just (ExitSuccess, out, _) -> pure out
    Just (code, _, err) -> expectationFailure ("xclip failed: " ++ show code ++ " " ++ err) >> pure ""
    Nothing -> expectationFailure "xclip did not finish in 10 seconds" >> pure ""
