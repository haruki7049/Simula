-- | Running the game for the tests, reading what it says, and skipping the tests which lack
-- something, with the reason.
module Simula.E2E.Game
  ( Simula (..),
    Setup,
    runningIn,
    needs,
    alongWith,
    clientEnvironment,
    logOf,
    eventuallyLogged,
    eventuallyLoggedWhere,
    withClient,
    seconds,
    repositoryRoot,
    whatIsMissing,
    missingTools,
    eventuallyIn,
    eventuallyFileWhere,
    withSimula,
    withSimulaConfigured,
    withSimulaEnvironment,
    withSimulaHeadless,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forM_, void)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe, isJust)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, findExecutable, getCurrentDirectory, listDirectory, removeDirectoryRecursive)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), openFile)
import System.Posix.Files (createSymbolicLink)
import System.Posix.Process (getProcessGroupIDOf)
import System.Posix.Signals (sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Temp (mkdtemp)
import System.Process
  ( CreateProcess (create_group, env, std_err, std_in, std_out),
    StdStream (UseHandle),
    createProcess,
    getPid,
    proc,
    readCreateProcessWithExitCode,
    terminateProcess,
    waitForProcess,
  )
import Test.Hspec (Expectation, Spec, SpecWith, around, aroundAll, expectationFailure, pendingWith)

-- | What tests run around, which gives each of them what it is given; or why they cannot run.
type Setup a = Either String ((a -> IO ()) -> IO ())

-- | The tests, around what the setup starts for them; or, when the setup says why they cannot
-- run, every one of them as pending with the reason. The tests are written once either way, so
-- the ones which are told of as skipped are the ones which would have run.
runningIn :: Setup a -> SpecWith a -> Spec
runningIn (Left reason) = around (\_ -> pendingWith reason)
runningIn (Right setup) = aroundAll setup

-- | Nothing lacking, or the reason why the tests cannot run.
needs :: Maybe String -> Either String ()
needs = maybe (Right ()) Left

-- | The setup which gives the tests the game and the value besides.
alongWith :: b -> ((Simula -> IO ()) -> IO ()) -> ((Simula, b) -> IO ()) -> IO ()
alongWith value setup tests = setup (\simula -> tests (simula, value))

-- What a running game is reached by.
data Simula = Simula
  { -- | The directory of the sockets of Wayland, which is the one of the test alone
    runtimeDir :: FilePath,
    -- | The name of the socket of the compositor of Simula
    socketName :: String
  }

-- | The environment of a client of the compositor of Simula.
clientEnvironment :: Simula -> IO [(String, String)]
clientEnvironment simula = do
  inherited <- getEnvironment
  pure $
    [("XDG_RUNTIME_DIR", runtimeDir simula), ("WAYLAND_DISPLAY", socketName simula)]
      ++ filter ((`notElem` ["XDG_RUNTIME_DIR", "WAYLAND_DISPLAY"]) . fst) inherited

-- | The log of the game so far.
logOf :: Simula -> IO String
logOf simula = do
  let logFile = runtimeDir simula </> "game.log"
  there <- doesFileExist logFile
  if there then readFile logFile >>= \contents -> length contents `seq` pure contents else pure ""

-- | Waits until the log of the game has the text.
eventuallyLogged :: Simula -> String -> Expectation
eventuallyLogged simula needle = eventuallyLoggedWhere simula needle (needle `isInfixOf`)

-- | Waits until the log of the game is what the test says it should be; the description is what the
-- failure says is missing.
eventuallyLoggedWhere :: Simula -> String -> (String -> Bool) -> Expectation
eventuallyLoggedWhere simula description found = go (100 :: Int)
  where
    go n = do
      contents <- logOf simula
      if found contents
        then pure ()
        else
          if n == 0
            then expectationFailure ("the log of the game does not say: " ++ description ++ "\n" ++ contents)
            else threadDelay (200 * 1000) >> go (n - 1)

-- | Runs the action while a client with a window of the program is connected to the
-- compositor of Simula, and stops the client after it.
withClient :: FilePath -> Simula -> IO a -> IO a
withClient program simula action = do
  environment <- clientEnvironment simula
  nowhere <- openFile "/dev/null" ReadWriteMode
  bracket
    (createProcess (proc program []) {env = Just environment, std_in = UseHandle nowhere, std_out = UseHandle nowhere, std_err = UseHandle nowhere})
    (\(_, _, _, handle) -> terminateProcess handle >> void (waitForProcess handle))
    (const action)

seconds :: Int
seconds = 1000000

-- | The root of the repository: the tests run in the directory of the package.
repositoryRoot :: IO FilePath
repositoryRoot = (</> ".." </> "..") <$> getCurrentDirectory

-- | What the tests lack, if they lack something.
whatIsMissing :: IO (Maybe String)
whatIsMissing = do
  root <- repositoryRoot
  tools <- mapM (\tool -> (,) tool <$> findExecutable tool) ["cage", "godot", "wl-copy", "wl-paste", "wev", "vulkaninfo"]
  plugin <- doesFileExist (root </> "godot" </> "bin" </> "linux" </> "libsimula-plugin.so")
  imported <- doesFileExist (root </> "godot" </> ".godot" </> "extension_list.cfg")
  software <- softwareVulkan
  pure $ case [tool | (tool, Nothing) <- tools] of
    absent@(_ : _) -> Just ("not found: " ++ unwords absent ++ " (enter the development shell)")
    []
      | not plugin -> Just "the plugin is not installed in godot/bin/linux (run `just build`)"
      | not imported -> Just "the Godot project is not imported (run `just import`)"
      | not software -> Just "there is no Vulkan driver which runs on the CPU (llvmpipe)"
      | otherwise -> Nothing

-- | The environment which makes Vulkan use the driver which runs on the CPU. The compositor
-- which has no screen cannot hand a GPU the images it would draw into.
softwareVulkanEnvironment :: [(String, String)]
softwareVulkanEnvironment = [("VK_LOADER_DRIVERS_SELECT", "*lvp*")]

-- | Whether the driver which runs on the CPU is there.
softwareVulkan :: IO Bool
softwareVulkan = do
  inherited <- getEnvironment
  result <- try (readCreateProcessWithExitCode (proc "vulkaninfo" ["--summary"]) {env = Just (softwareVulkanEnvironment ++ inherited)} "")
  pure $ case result of
    Right (ExitSuccess, out, _) -> "llvmpipe" `isInfixOf` out
    Right _ -> False
    Left (_ :: SomeException) -> False

-- | What of the programs is not found.
missingTools :: [String] -> IO (Maybe String)
missingTools wanted = do
  tools <- mapM (\tool -> (,) tool <$> findExecutable tool) wanted
  pure $ case [tool | (tool, Nothing) <- tools] of
    [] -> Nothing
    absent -> Just ("not found: " ++ unwords absent)

-- | Waits until the file has the text.
eventuallyIn :: FilePath -> String -> Expectation
eventuallyIn path needle = eventuallyFileWhere 100 path ("the text: " ++ needle) (needle `isInfixOf`)

-- | Waits (that many times 0.2 seconds) until the contents of the file are what the test says; the
-- description is what the failure says is missing.
eventuallyFileWhere :: Int -> FilePath -> String -> (String -> Bool) -> Expectation
eventuallyFileWhere tries path description found = go tries
  where
    go n = do
      there <- doesFileExist path
      contents <- if there then readFile path >>= \text -> length text `seq` pure text else pure ""
      if found contents
        then pure ()
        else
          if n == 0
            then expectationFailure (path ++ " does not have " ++ description ++ "\n" ++ contents)
            else threadDelay (200 * 1000) >> go (n - 1)

-- | Starts the game as the only client of cage, waits until its compositor listens, runs the
-- tests, and stops everything.
withSimula :: (Simula -> IO ()) -> IO ()
withSimula = withSimulaConfigured Nothing

-- | The same, with the text of a configuration file, if there is one: Simula makes its own
-- without it.
withSimulaConfigured :: Maybe String -> (Simula -> IO ()) -> IO ()
withSimulaConfigured = withSimulaEnvironment []

-- | The same, with variables of the environment for the game besides.
withSimulaEnvironment :: [(String, String)] -> Maybe String -> (Simula -> IO ()) -> IO ()
withSimulaEnvironment = withSimulaIn True

-- | Starts the game with nothing under it, as on a tty: no compositor and no display, so the
-- game runs on the headless display server, the mouse is captured from the start and the key
-- bindings work. @{directory}@ in the value of a variable is the directory of the test.
withSimulaHeadless :: [(String, String)] -> Maybe String -> (Simula -> IO ()) -> IO ()
withSimulaHeadless = withSimulaIn False

withSimulaIn :: Bool -> [(String, String)] -> Maybe String -> (Simula -> IO ()) -> IO ()
withSimulaIn underCage given configuration tests = do
  root <- repositoryRoot
  inherited <- getEnvironment
  -- SIMULA_E2E_GPU leaves the GPU to the game, as on a tty, so that the clients can give it DMA-BUFs
  let softwareVulkan' = [entry | Nothing <- [lookup "SIMULA_E2E_GPU" inherited], entry <- softwareVulkanEnvironment]
  directory <- mkdtemp "/tmp/simula-e2e"
  -- SIMULA_E2E_DEBUG adds entries to SIMULA_DEBUG of the game, for trying one more thing on a test
  let moreDebug = maybe "" ("," ++) (lookup "SIMULA_E2E_DEBUG" inherited)
      extra = [(name, replaceAll "{directory}" directory value ++ (if name == "SIMULA_DEBUG" then moreDebug else "")) | (name, value) <- given]
  forM_ configuration $ \text -> do
    createDirectoryIfMissing True (directory </> "config" </> "Simula")
    writeFile (directory </> "config" </> "Simula" </> "config.dhall") text
  -- SIMULA_E2E_XR runs the game with the headset: the runtime of OpenXR (WiVRn) is found by the
  -- socket in the runtime directory and by the file of its configuration, which the directory
  -- of the test hides
  let wantsHeadset = isJust (lookup "SIMULA_E2E_XR" inherited)
  openxrEnvironment <-
    if wantsHeadset
      then do
        let home = fromMaybe "" (lookup "HOME" inherited)
            runtimeJson = home </> ".config" </> "openxr" </> "1" </> "active_runtime.json"
        forM_ (lookup "XDG_RUNTIME_DIR" inherited) $ \real -> createSymbolicLink (real </> "wivrn") (directory </> "wivrn")
        pure [("XR_RUNTIME_JSON", runtimeJson)]
      else pure []
  let logFile = directory </> "game.log"
      clean = [(k, v) | (k, v) <- inherited, k `notElem` ["WAYLAND_DISPLAY", "XDG_RUNTIME_DIR", "XDG_CONFIG_HOME", "XDG_DATA_HOME", "DISPLAY"]]
      environment =
        [ ("XDG_RUNTIME_DIR", directory),
          -- The configuration and the data of Godot are the ones of the test alone
          ("XDG_CONFIG_HOME", directory </> "config"),
          ("XDG_DATA_HOME", directory </> "data"),
          ("WLR_BACKENDS", "headless"),
          ("WLR_RENDERER", "pixman"),
          ("WLR_LIBINPUT_NO_DEVICES", "1")
        ]
          -- DEBUG keeps the game from starting VR
          ++ [("DEBUG", "1") | not wantsHeadset]
          ++ extra
          ++ openxrEnvironment
          ++ softwareVulkan'
          ++ filter ((`notElem` map fst extra) . fst) clean
      game = "exec godot --path " ++ show (root </> "godot") ++ " $(test -n \"$SIMULA_E2E_XR\" || echo --xr-mode off) --quit-after 1000000000 ${SIMULA_E2E_MAX_FPS:+--max-fps $SIMULA_E2E_MAX_FPS} ${SIMULA_E2E_RESOLUTION:+--resolution $SIMULA_E2E_RESOLUTION} >" ++ show logFile ++ " 2>&1"
      stop handle = do
        group <- try (getProcessGroupIDOf =<< maybe (fail "no pid") pure =<< getPid handle)
        case group of
          Right g -> do
            void (try (signalProcessGroup sigTERM g) :: IO (Either SomeException ()))
            threadDelay (500 * 1000)
            void (try (signalProcessGroup sigKILL g) :: IO (Either SomeException ()))
          Left (_ :: SomeException) -> pure ()
        void (try (waitForProcess handle) :: IO (Either SomeException ExitCode))
  nowhere <- openFile "/dev/null" ReadWriteMode
  bracket
    (createProcess (if underCage then proc "cage" ["--", "sh", "-c", game] else proc "sh" ["-c", game]) {env = Just environment, create_group = True, std_in = UseHandle nowhere, std_out = UseHandle nowhere, std_err = UseHandle nowhere})
    (\(_, _, _, handle) -> stop handle)
    ( \(_, _, _, _) ->
        ( do
            name <- waitForSocket logFile
            tests (Simula directory name)
        )
          `finally` do
            -- SIMULA_E2E_KEEP_PICTURES names a directory which the pictures of the game (screenshot) are copied to
            let kept = lookup "SIMULA_E2E_KEEP_PICTURES" inherited
            forM_ kept $ \target ->
              void
                ( try
                    ( do
                        createDirectoryIfMissing True target
                        names <- listDirectory directory
                        forM_ [n | n <- names, ".png" `isSuffixOf` n] $ \n -> copyFile (directory </> n) (target </> n)
                    ) ::
                    IO (Either SomeException ())
                )
            void (try (removeDirectoryRecursive directory) :: IO (Either SomeException ()))
    )

-- | Every place where the first text is in the third is the second.
replaceAll :: String -> String -> String -> String
replaceAll needle replacement = go
  where
    go [] = []
    go text@(c : rest)
      | needle `isPrefixOf` text = replacement ++ go (drop (length needle) text)
      | otherwise = c : go rest

-- | Waits until the log of the game says which socket its compositor listens on.
waitForSocket :: FilePath -> IO String
waitForSocket logFile = go (600 :: Int)
  where
    go 0 = do
      contents <- readLog
      expectationFailure ("the compositor of Simula did not listen in 60 seconds; the log of the game:\n" ++ contents) >> pure ""
    go n = do
      contents <- readLog
      case [name | line <- lines contents, Just name <- [socketOf line]] of
        (name : _) -> pure name
        [] -> threadDelay (100 * 1000) >> go (n - 1)
    readLog = do
      there <- doesFileExist logFile
      if there then readFile logFile >>= \s -> length s `seq` pure s else pure ""
    -- "[WAYLAND] Listening on wayland-2. Run a client with ..."
    socketOf line
      | "[WAYLAND] Listening on " `isPrefixOf` line = Just (takeWhile (/= '.') (drop (length "[WAYLAND] Listening on ") line))
      | otherwise = Nothing
