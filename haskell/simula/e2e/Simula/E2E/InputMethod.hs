-- | fcitx5 as the input method of the game, and a terminal to type into.
module Simula.E2E.InputMethod
  ( missingInputMethod,
    withInputMethod,
    withFcitx,
    typedInto,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (void)
import Data.List (isPrefixOf, isSuffixOf, tails)
import Simula.E2E.Game (Simula (..), clientEnvironment, eventuallyLogged, eventuallyLoggedWhere, logOf, repositoryRoot, withSimula)
import System.Directory (findExecutable, listDirectory)
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, hGetContents', hSetEncoding, openFile, openTempFile, utf8)
import System.Process
  ( CreateProcess (env, std_err, std_in, std_out),
    StdStream (UseHandle),
    callProcess,
    createProcess,
    proc,
    terminateProcess,
    waitForProcess,
  )
import Test.Hspec (expectationFailure)

-- | What the tests of the input method lack besides what the others do, if the others have all.
missingInputMethod :: IO (Maybe String)
missingInputMethod = do
  tools <- mapM (\tool -> (,) tool <$> findExecutable tool) ["fcitx5", "foot", "python3", "xkbcli"]
  pure $ case [tool | (tool, Nothing) <- tools] of
    [] -> Nothing
    absent -> Just ("not found: " ++ unwords absent ++ " (enter the development shell)")

-- | Runs the game, and fcitx5 as the input method of it, which is stopped after the tests.
-- fcitx5 has a configuration, a session and a display of its own: the ones of the person who
-- runs the tests are not for it, as it would take the place of their input method.
withInputMethod :: (Simula -> IO ()) -> IO ()
withInputMethod tests = withSimula $ \simula -> withFcitx simula (tests simula)

-- | Runs the action while fcitx5 serves the seat of the game, with a configuration of its own.
withFcitx :: Simula -> IO a -> IO a
withFcitx simula action = do
  inherited <- clientEnvironment simula
  let own = runtimeDir simula
      private = [("XDG_CONFIG_HOME", own </> "client-config"), ("XDG_DATA_HOME", own </> "client-data"), ("XDG_CACHE_HOME", own </> "client-cache")]
      environment = private ++ filter ((`notElem` ("DISPLAY" : "DBUS_SESSION_BUS_ADDRESS" : map fst private)) . fst) inherited
  nowhere <- openFile "/dev/null" ReadWriteMode
  bracket
    (createProcess (proc "fcitx5" []) {env = Just environment, std_in = UseHandle nowhere, std_out = UseHandle nowhere, std_err = UseHandle nowhere})
    (\(_, _, _, handle) -> terminateProcess handle >> void (waitForProcess handle))
    (\_ -> eventuallyLogged simula "[INPUT METHOD] An input method serves the seat" >> action)

-- | Starts a terminal (foot) whose shell reads one line into a file, waits until the input method
-- serves its text field, types the keys into cage, and returns the line which the shell has read.
typedInto :: Simula -> [String] -> IO String
typedInto simula keys = do
  environment <- clientEnvironment simula
  root <- repositoryRoot
  served <- length . occurrences "[INPUT METHOD] A text field is served" <$> logOf simula
  (file, handle) <- openTempFile (runtimeDir simula) "typed"
  hClose handle
  cage <- compositorSocket simula
  nowhere <- openFile "/dev/null" ReadWriteMode
  bracket
    (createProcess (proc "foot" ["sh", "-c", "head -n1 > " ++ show file]) {env = Just environment, std_in = UseHandle nowhere, std_out = UseHandle nowhere, std_err = UseHandle nowhere})
    (\(_, _, _, handle') -> terminateProcess handle' >> void (waitForProcess handle'))
    ( \_ -> do
        eventuallyLoggedWhere simula "the input method serves the text field of the terminal" $ \contents ->
          length (occurrences "[INPUT METHOD] A text field is served" contents) > served
        callProcess "python3" ((root </> "haskell" </> "simula" </> "e2e" </> "type_keys.py") : cage : keys)
        eventuallyRead file
    )
  where
    occurrences needle haystack = [() | rest <- tails haystack, needle `isPrefixOf` rest]

-- | Waits until the shell has read its line into the file, and gives it.
eventuallyRead :: FilePath -> IO String
eventuallyRead file = go (50 :: Int)
  where
    go n = do
      contents <- readFileStrict
      if '\n' `elem` contents
        then pure contents
        else
          if n == 0
            then expectationFailure ("no line was typed into the text field; the file has " ++ show contents) >> pure contents
            else threadDelay (200 * 1000) >> go (n - 1)
    readFileStrict = do
      handle <- openFile file ReadMode
      hSetEncoding handle utf8
      contents <- hGetContents' handle
      hClose handle
      pure contents

-- | The socket of cage, which the game runs under: the other one of the directory of the test.
compositorSocket :: Simula -> IO FilePath
compositorSocket simula = do
  names <- listDirectory (runtimeDir simula)
  case [name | name <- names, "wayland-" `isPrefixOf` name, not (".lock" `isSuffixOf` name), name /= socketName simula] of
    (name : _) -> pure (runtimeDir simula </> name)
    [] -> expectationFailure "cage has no socket" >> pure ""
