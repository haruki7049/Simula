-- | Firefox for the tests: the page which tells a server of the test what it hears, the profile,
-- and what the game and Firefox said when a test fails.
module Simula.E2E.Firefox
  ( launchesFromEnvironment,
    presentsOf,
    withPageServer,
    seedProfile,
    stopFirefox,
    reportingTheGame,
  )
where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, onException, try)
import Control.Monad (forM_, unless, void, when)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, tails)
import Simula.E2E.Game (Simula (..), logOf)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, hPutStr, openFile, stderr)
import System.Process
  ( CreateProcess (std_err, std_out),
    StdStream (UseHandle),
    callProcess,
    createProcess,
    proc,
    readCreateProcessWithExitCode,
    terminateProcess,
    waitForProcess,
  )
import Test.Hspec (expectationFailure)

-- | How many times a launcher starts Firefox in a row.
firefoxLaunches :: Int
firefoxLaunches = 3

-- | How many times, if SIMULA_E2E_LAUNCHES says (to catch what happens now and then).
launchesFromEnvironment :: IO Int
launchesFromEnvironment = maybe firefoxLaunches read <$> lookupEnv "SIMULA_E2E_LAUNCHES"

-- | What the lines of perf in the log say about how many frames of windows were shown (presents), one
-- number for every second which was told of.
presentsOf :: String -> [Int]
presentsOf contents = [read digits | line <- lines contents, "[PERF]" `isInfixOf` line, Just rest <- [after "; presents " line], let digits = takeWhile (`elem` ['0' .. '9']) rest, not (null digits)]
  where
    after needle haystack = case [drop (length needle) t | t <- tails haystack, needle `isPrefixOf` t] of
      found : _ -> Just found
      [] -> Nothing

-- | Runs a small server for the page of Firefox, which logs what it is asked for (to page.log, in
-- the directory of the test), and gives the action its port.
withPageServer :: Simula -> (Int -> IO a) -> IO a
withPageServer simula action = do
  let directory = runtimeDir simula </> "page"
      logFile = runtimeDir simula </> "page.log"
  createDirectoryIfMissing True directory
  writeFile (directory </> "page.html") $
    unlines
      [ "<!doctype html><title>page</title><input autofocus>",
        "<script>",
        "const round = location.search.slice(1);",
        "const hit = what => fetch('/hit/' + round + '/' + what).catch(() => {});",
        "hit('loaded');",
        "addEventListener('keydown', event => hit('key-' + event.code));",
        "addEventListener('mousedown', event => hit('mousedown'));",
        "addEventListener('mouseup', event => hit('mouseup'));",
        "for (const name of ['pointerdown', 'pointerup', 'click', 'auxclick', 'contextmenu']) addEventListener(name, event => hit(name + (event.metaKey ? '-meta' : '-plain')));",
        "let moved = 0;",
        "addEventListener('mousemove', event => { if (Date.now() - moved > 500) { moved = Date.now(); hit('mousemove'); } });",
        "let last = 0;",
        "function frame(time) { if (time - last > 500) { last = time; hit('frame'); } requestAnimationFrame(frame); }",
        "requestAnimationFrame(frame);",
        "</script>"
      ]
  output <- openFile logFile WriteMode
  bracket
    (createProcess (proc "python3" ["-u", "-m", "http.server", "0", "--bind", "127.0.0.1", "--directory", directory]) {std_out = UseHandle output, std_err = UseHandle output})
    (\(_, _, _, handle) -> terminateProcess handle >> void (waitForProcess handle) >> hClose output)
    ( \_ -> do
        let find = do
              there <- doesFileExist logFile
              contents <- if there then readFile logFile >>= \text -> length text `seq` pure text else pure ""
              pure [read digits | line <- lines contents, "Serving HTTP" `isInfixOf` line, (_ : digits : _) <- [dropWhile (/= "port") (words line)], all (`elem` ['0' .. '9']) digits]
            wait :: Int -> IO Int
            wait n = do
              ports <- find
              case ports of
                (port : _) -> pure port
                [] | n == 0 -> expectationFailure "the server of the page did not start" >> pure 0
                [] -> threadDelay (100 * 1000) >> wait (n - 1)
        wait 100 >>= action
    )

-- | Copies the settings and the extensions of a profile into the profile of the test: not the
-- cookies, the logins, the history or the session, which are the person's own.
seedProfile :: FilePath -> FilePath -> IO ()
seedProfile profile from = do
  forM_ ["prefs.js", "user.js", "extensions.json", "extension-settings.json", "extension-preferences.json", "addons.json", "containers.json", "handlers.json", "xulstore.json", "search.json.mozlz4", "compatibility.ini"] $ \name -> do
    there <- doesFileExist (from </> name)
    when there (copyFile (from </> name) (profile </> name))
  callProcess "cp" ["-r", from </> "extensions", profile </> "extensions"]

-- | Stops the Firefox which the test started: they were told of the directory of the test.
stopFirefox :: Simula -> IO ()
stopFirefox simula = void (try (callProcess "pkill" ["-f", runtimeDir simula]) :: IO (Either SomeException ()))

-- | Runs the test, and when it fails, tells what the game said of the windows and the focus first.
reportingTheGame :: Simula -> IO a -> IO a
reportingTheGame simula action =
  action `onException` do
    contents <- logOf simula
    hPutStr stderr (unlines (filter (\line -> not (any (`isInfixOf` line) ["Clipboard is not supported", "clipboard_get", "VK_", "quirks.", "createInfo", "appinfo"])) (lines contents)))
    -- What Firefox said itself, and which of its processes are there
    files <- listDirectory (runtimeDir simula)
    forM_ [file | file <- files, "firefox" `isPrefixOf` file, ".log" `isSuffixOf` file] $ \file -> do
      text <- readFile (runtimeDir simula </> file)
      hPutStr stderr (file ++ ":\n" ++ unlines (reverse (take 15 (reverse (lines text)))))
      -- With WAYLAND_DEBUG, what the pointer and the keyboard were told
      let events = [line | line <- lines text, any (`isInfixOf` line) ["wl_pointer#", "wl_keyboard#"], not ("-> " `isInfixOf` line)]
      -- And how it set up its subsurfaces and what input they take
      let setup = [line | line <- lines text, any (`isInfixOf` line) ["get_subsurface", "set_input_region", "create_region", "wl_region#"], "-> " `isInfixOf` line]
      unless (null setup) $ hPutStr stderr (file ++ " set up its surfaces so:\n" ++ unlines (take 40 setup))
      unless (null events) $ hPutStr stderr (file ++ " has " ++ show (length events) ++ " events of the pointer and the keyboard, " ++ show (length (filter (isInfixOf ".button(") events)) ++ " of them buttons and " ++ show (length (filter (isInfixOf ".leave(") events)) ++ " leaves; the first and the last:\n" ++ unlines (take 25 events ++ ["..."] ++ reverse (take 10 (reverse events))))
    (_, processes, _) <- readCreateProcessWithExitCode (proc "ps" ["-eo", "pid,stat,etimes,args", "--width", "200"]) ""
    hPutStr stderr (unlines (filter (isInfixOf (runtimeDir simula)) (lines processes)))
