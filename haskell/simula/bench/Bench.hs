-- | Runs the game by itself at every scale, with @bench@ in @SIMULA_DEBUG@, and tells what it cost in a
-- table (see "Simula.Bench"). Nobody has to do anything while it runs: the compositor starts
-- clients and puts their windows at distances in front of the head. With a headset which is
-- connected, it is measured there.
--
-- It needs the plugin to be installed (@just build@), a GPU and a desktop, so it is run with
-- @just bench@, and CI does not run it. @SIMULA_DEBUG@ tells it what to do (see "Simula.Debug"):
--
-- * @bench-scales@: the scales to measure, separated by plus signs (@bench-scales=1+2+4@)
-- * @bench-xr=off@: runs without the headset, on the desktop
-- * @bench-vsync=off@: lets the game draw as fast as it can (for the desktop)
-- * @bench-project@: the Godot project (@../../godot@, as @cabal bench@ runs in the
--   directory of the package)
--
-- The other entries are handed to the game as they are.
module Main (main) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forM, unless, void, when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (intercalate, isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text.IO qualified as Text
import Simula.Bench
import Simula.Config (Configuration (..), defaultConfiguration, renderConfiguration)
import Simula.Debug (entries, entryValue)
import System.Directory (createDirectoryIfMissing, createDirectoryLink, doesDirectoryExist, getHomeDirectory, getTemporaryDirectory)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (BufferMode (..), Handle, IOMode (..), hClose, hFlush, hGetLine, hIsEOF, hPutStrLn, hSetBuffering, stderr, stdout, withFile)
import System.Posix.Process (getProcessID)
import System.Process (CreateProcess (..), StdStream (..), createPipe, createProcess, interruptProcessGroupOf, proc, terminateProcess, waitForProcess)
import System.Timeout (timeout)
import Text.Read (readMaybe)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  debug <- lookupEnv "SIMULA_DEBUG"
  let scales = maybe [1, 2, 4] parseScales (entryValue "bench-scales" debug)
  mapM_ (\s -> when (s < 1 || s > 4) (hPutStrLn stderr ("scale " ++ show s ++ " is not between 1 and 4") >> exitFailure)) scales
  pid <- getProcessID
  temporary <- getTemporaryDirectory
  let root = temporary </> ("simula-bench-" ++ show pid)
  createDirectoryIfMissing True root
  let wantsHeadset = entryValue "bench-xr" debug /= Just "off"
  runs <- forM scales (run debug root)
  let samples = concatMap (\(measured, _, _) -> measured) runs
      rows = summarize samples
      found =
        problems scenario rows
          ++ concat [["scale " ++ show s ++ ": the game did not tell that it was done"] | (s, (_, finished, _)) <- zip scales runs, not finished]
          ++ concat [["scale " ++ show s ++ ": the headset did not start, so this was measured without it (see the log)"] | wantsHeadset, (s, (_, _, headset)) <- zip scales runs, not headset]
  putStrLn ""
  putStr (renderTable rows)
  putStrLn ""
  putStrLn ("logs: " ++ root)
  unless (null found) $ do
    putStrLn "The table cannot be trusted:"
    mapM_ (putStrLn . ("  " ++)) found
    exitFailure
  where
    parseScales text = [s | word <- words (map (\c -> if c == '+' then ' ' else c) text), Just s <- [readMaybe word]]

-- | Runs the game at the scale, and gives the seconds it measured, whether it told that it
-- was done, and whether the headset started.
run :: Maybe String -> FilePath -> Int -> IO ([Sample], Bool, Bool)
run debug root scale = do
  let directory = root </> ("scale-" ++ show scale)
      config = directory </> "config" </> "Simula"
      logPath = directory </> "godot.log"
  createDirectoryIfMissing True config
  -- A configuration of its own, so that the one of the user is left alone
  Text.writeFile (config </> "config.dhall") (renderConfiguration defaultConfiguration {_outputScale = fromIntegral scale})
  linkRuntime (directory </> "config")
  let project = fromMaybe "../../godot" (entryValue "bench-project" debug)
      xr = entryValue "bench-xr" debug
      vsync = entryValue "bench-vsync" debug
      -- What the game is told: the entries which are not for this driver, and bench
      forGame = intercalate "," ("bench" : [maybe name (\v -> name ++ "=" ++ v) given | (name, given) <- entries debug, not ("bench" `isPrefixOf` name)])
  environment <- getEnvironment
  let arguments =
        ["--path", project, "--display-driver", "wayland"]
          ++ concat [["--xr-mode", "off"] | xr == Just "off"]
          ++ ["--disable-vsync" | vsync == Just "off"]
  (reading, writing) <- createPipe
  (_, _, _, handle) <-
    createProcess
      (proc "godot" arguments)
        { env = Just (("SIMULA_DEBUG", forGame) : ("XDG_CONFIG_HOME", directory </> "config") : filter ((`notElem` ["SIMULA_DEBUG", "XDG_CONFIG_HOME"]) . fst) environment),
          std_out = UseHandle writing,
          std_err = UseHandle writing,
          create_group = True
        }
  putStrLn ("[bench] scale " ++ show scale ++ ": the game runs, for about " ++ show (round total :: Int) ++ " seconds; log " ++ logPath)
  -- If the game does not say that it is done, it is stopped all the same
  void $ forkIO $ do
    threadDelay (round ((total + 40) * 1000000))
    void (try (interruptProcessGroupOf handle) :: IO (Either IOException ()))
  collected <- newIORef []
  finished <- newIORef False
  headset <- newIORef False
  withFile logPath WriteMode $ \logHandle ->
    readLines reading logHandle $ \line -> do
      case parseSample line of
        Just sample -> modifyIORef' collected (sample :)
        Nothing -> pure ()
      when (benchPrefix `isInfixOf` line && "phase" `isInfixOf` line) (putStrLn ("[bench] " ++ drop (length benchPrefix) (dropWhile (/= '[') line)))
      when (isVrReady line) (modifyIORef' headset (const True))
      when (doneLine `isInfixOf` line) $ do
        modifyIORef' finished (const True)
        void (try (interruptProcessGroupOf handle) :: IO (Either IOException ()))
  stopped <- timeout 20000000 (waitForProcess handle)
  when (isNothing stopped) (terminateProcess handle >> void (waitForProcess handle))
  hClose reading
  (,,) . reverse <$> readIORef collected <*> readIORef finished <*> readIORef headset
  where
    total = sum (map phaseSeconds scenario)

-- | The OpenXR loader looks for the runtime of the user (WiVRn, for one) in @openxr@ in the
-- directory of the configuration, which the game is given another of, so it is linked there.
linkRuntime :: FilePath -> IO ()
linkRuntime fakeConfigHome = do
  configured <- lookupEnv "XDG_CONFIG_HOME"
  home <- getHomeDirectory
  let real = case configured of
        Just directory | not (null directory) -> directory
        _ -> home </> ".config"
  present <- doesDirectoryExist (real </> "openxr")
  when present (createDirectoryLink (real </> "openxr") (fakeConfigHome </> "openxr"))

-- | Hands every line to the action, and writes it to the log, until there is no more.
readLines :: Handle -> Handle -> (String -> IO ()) -> IO ()
readLines reading logHandle action = loop
  where
    loop = do
      end <- hIsEOF reading
      unless end $ do
        line <- hGetLine reading
        hPutStrLn logHandle line
        hFlush logHandle
        action line
        loop
