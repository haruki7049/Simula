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

import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Exception (SomeException, bracket, onException, try)
import Control.Monad (forM_, unless, void, when)
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, tails)
import Network.HTTP.Types (hContentType, status200, status404, statusCode)
import Network.Wai (httpVersion, rawPathInfo, rawQueryString, requestMethod, responseLBS)
import Network.Wai.Handler.Warp (withApplication)
import Simula.E2E.Game (Simula (..), logOf)
import System.Directory (copyFile, doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hPutStr, stderr)
import System.Posix.IO (OpenFileFlags (..), OpenMode (WriteOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.IO.ByteString (fdWrite)
import System.Process (callProcess, proc, readCreateProcessWithExitCode)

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
-- the directory of the test, a line for every request: @GET /hit/1/loaded HTTP/1.1 404@), and
-- gives the action its port. The log is written through a descriptor, not a handle: the tests
-- read it with handles of this process while it is open, which a handle for writing would lock.
withPageServer :: Simula -> (Int -> IO a) -> IO a
withPageServer simula action =
  bracket (openFd (runtimeDir simula </> "page.log") WriteOnly defaultFileFlags {creat = Just 0o644, trunc = True, append = True}) closeFd $ \output -> do
    lock <- newMVar ()
    let application request respond = do
          let path = rawPathInfo request
              status = if path == Char8.pack "/page.html" then status200 else status404
          withMVar lock $ \_ -> do
            void (fdWrite output (Char8.unwords [requestMethod request, path <> rawQueryString request, Char8.pack (show (httpVersion request)), Char8.pack (show (statusCode status))] <> Char8.pack "\n"))
          respond $
            if status == status200
              then responseLBS status200 [(hContentType, Char8.pack "text/html")] (Lazy.fromStrict (Char8.pack page))
              else responseLBS status404 [] Lazy.empty
    withApplication (pure application) action
  where
    page =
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
