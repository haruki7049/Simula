-- | End-to-end tests: the game runs for real, as a client of a compositor which has no screen
-- (cage on the headless backend of wlroots), and the real clients of wl-clipboard talk to the
-- compositor of Simula.
--
-- Everything which is needed (the tools, Vulkan with a software driver, the plugin which `just
-- build` installs) is looked for first, and a test which lacks something is skipped with the
-- reason, so that `cabal test` passes on a machine which has no GPU or no desktop tools.
module Main (main) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (SomeException, bracket, finally, onException, try)
import Control.Monad (forM, forM_, replicateM, unless, void, when)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, tails)
import Data.Maybe (fromMaybe, isJust)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, findExecutable, getCurrentDirectory, getTemporaryDirectory, listDirectory, removeDirectoryRecursive)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, hGetContents', hGetLine, hIsEOF, hPutStr, hPutStrLn, hSetEncoding, openFile, openTempFile, stderr, utf8)
import System.Posix.Files (createSymbolicLink)
import System.Posix.Process (getProcessGroupIDOf)
import System.Posix.Signals (sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Temp (mkdtemp)
import System.Process
  ( CreateProcess (create_group, env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    callProcess,
    createProcess,
    getPid,
    proc,
    readCreateProcessWithExitCode,
    readProcessWithExitCode,
    terminateProcess,
    waitForProcess,
  )
import System.Timeout (timeout)
import Test.Hspec
  ( Expectation,
    aroundAll,
    describe,
    expectationFailure,
    hspec,
    it,
    pendingWith,
    runIO,
    shouldBe,
    shouldNotSatisfy,
    shouldSatisfy,
  )

main :: IO ()
main = hspec $ do
  missing <- runIO whatIsMissing
  describe "the clipboard between the clients of Simula" $ case missing of
    Just reason -> it "copies in one client and pastes in another" $ pendingWith reason
    Nothing ->
      aroundAll withSimula $ do
        it "pastes the text which another client copied" $ \simula ->
          roundTrip simula "hello, Simula\n"
        it "keeps the characters which are not ASCII" $ \simula ->
          roundTrip simula "日本語のテキスト, café, 🙂"
        it "pastes the latest copy when there are several" $ \simula -> do
          copy simula "the first"
          roundTrip simula "the second"
        it "pastes text which is larger than a pipe holds" $ \simula ->
          roundTrip simula (concat (replicate 20000 "0123456789abcdef\n"))

  describe "the default resolution of a window" $ case missing of
    Just reason -> it "starts a window at the size of the configuration" $ pendingWith reason
    Nothing -> do
      aroundAll (withSimulaConfigured (Just resolutionConfiguration)) $
        it "starts a window at the size of the configuration" $ \simula -> do
          eventuallyLogged simula "[CONFIG] The windows start at 800 by 600"
          withClient "wev" simula $
            -- wev draws its window at the size which it is told, and its own size is 640 by 480
            eventuallyLogged simula ": 800x600 pixels in shared memory"
      aroundAll withSimula $
        it "leaves the size to the client without the configuration" $ \simula ->
          withClient "wev" simula $ do
            eventuallyLogged simula ": 640x480 pixels in shared memory"
            logOf simula >>= (`shouldNotSatisfy` ("windows start" `isInfixOf`))

  describe "the default scale of a window" $ case missing of
    Just reason -> it "starts a window at the scale of the configuration" $ pendingWith reason
    Nothing -> do
      aroundAll (withSimulaConfigured (Just scaleConfiguration)) $
        it "starts a window at the scale of the configuration" $ \simula -> do
          eventuallyLogged simula "[CONFIG] The windows start at a scale of 2.0"
          withClient "wev" simula $ do
            eventuallyLogged simula " starts at a scale of 2.0"
            -- The scale is of how large it is shown, not of how many pixels it has
            eventuallyLogged simula ": 640x480 pixels in shared memory"
      aroundAll withSimula $
        it "does not scale a window without the configuration" $ \simula ->
          withClient "wev" simula $ do
            eventuallyLogged simula ": 640x480 pixels in shared memory"
            logOf simula >>= (`shouldNotSatisfy` ("starts at a scale" `isInfixOf`))

  describe "drag and drop" $ do
    -- A client of our own, which drags and drops on itself, is built here. The left button is
    -- pressed and let go of by the game itself (the entry @button@ of SIMULA_DEBUG), as there is
    -- no device to do it, once the pointer is over the window of the client.
    built <- runIO buildDndClient
    case (missing, built) of
      (Just reason, _) -> it "drops text which a Wayland client drags" $ pendingWith reason
      (_, Left reason) -> it "drops text which a Wayland client drags" $ pendingWith reason
      (Nothing, Right client) -> do
        aroundAll (withSimulaEnvironment [("SIMULA_DEBUG", "button=1+3")] Nothing) $
          it "drops text which a Wayland client drags" $ \simula ->
            withDndClient simula client [] $ \output -> do
              eventuallyOutput output "READY"
              eventuallyOutput output "STARTED"
              eventuallyLogged simula "[DRAG] A drag started"
              eventuallyOutput output "ENTERED"
              eventuallyOutput output "DROPPED dragged from a Wayland client"
              eventuallyOutput output "FINISHED"
        aroundAll (withSimulaEnvironment [("SIMULA_DEBUG", "button=2+6")] Nothing) $
          it "shows the icon of a drag while it goes on, and takes it away after" $ \simula ->
            withDndClient simula client ["icon"] $ \output -> do
              eventuallyOutput output "STARTED"
              -- The window of the client and the icon are two windows with pixels
              eventuallyLoggedWhere simula "two windows with pixels (the client, and the icon of the drag)" $ \contents ->
                length (filter (\line -> "[WAYLAND] Window " `isPrefixOf` line && " pixels in shared memory" `isInfixOf` line) (lines contents)) >= 2
              eventuallyOutput output "DROPPED dragged from a Wayland client"
              eventuallyLogged simula "[DRAG] The icon of the drag is gone"
  describe "a client which a launcher starts" $ do
    -- The game runs as on a tty, with nothing under it, and the keys are given by the game's own
    -- file (inject-keys of SIMULA_DEBUG). fuzzel is the launcher, which a binding of Meta+P starts,
    -- and the client is wev, which tells in the log what it hears: where the keyboard focus goes
    -- and which keys arrive.
    lacking <- runIO (maybe missingLauncher (pure . Just) missing)
    case lacking of
      Just reason -> it "gives the keyboard to the client which fuzzel starts" $ pendingWith reason
      Nothing ->
        aroundAll (withSimulaHeadless [("SIMULA_DEBUG", "keys,inject-keys={directory}/keys.txt")] (Just (launcherConfiguration 1))) $
          -- Every round is a launcher and a client of its own, one after the other as a person does,
          -- and each has to get the keyboard focus and the keys
          it "gives the keyboard to the client which fuzzel starts" $ \simula -> do
            createDirectoryIfMissing True (runtimeDir simula </> "data" </> "applications")
            forM_ [1 .. launches] $ \round' -> do
              let output = runtimeDir simula </> ("wev" ++ show round' ++ ".log")
              writeFile (runtimeDir simula </> "data" </> "applications" </> ("wevtest" ++ show round' ++ ".desktop")) (wevEntry round' output)
              -- Meta+P, then the name of the entry and Enter
              typeKeys simula [[meta, keyP]]
              eventuallyLoggedWhere simula ("the launcher of round " ++ show round') $ \contents ->
                length (filter ("A surface of the layer shell: launcher" `isInfixOf`) (lines contents)) >= round'
              typeKeys simula (map (: []) [keyW, keyE, keyV, keyT, keyE, keyS, keyT, keyDigit round', keyEnter])
              eventuallyIn output "wl_keyboard] enter"
              typeKeys simula [[keyA]]
              eventuallyIn output "key: 38; state: 1 (pressed)"
  describe "Firefox which a launcher starts" $ do
    -- The same as the test with wev, with the client which is the trouble: the page of Firefox
    -- tells a small server of the test when it has loaded, which keys it hears and, now and then,
    -- that a frame was drawn (requestAnimationFrame, which waits for the compositor), so that
    -- "no input" and "no screen updates" are told apart. Once with dmabuf=copy, once without.
    lacking <- runIO (maybe (missingTools ["fuzzel", "firefox", "python3", "pkill", "fcitx5"]) (pure . Just) missing)
    seed <- runIO (lookupEnv "SIMULA_E2E_FIREFOX_PROFILE")
    launchCount <- runIO launchesFromEnvironment
    forM_ [("with the settings and the extensions of the profile in SIMULA_E2E_FIREFOX_PROFILE", "", False, 1), ("without dmabuf=copy", "", False, 1), ("with dmabuf=copy", ",dmabuf=copy", False, 1), ("with fcitx5 serving the seat", "", True, 1), ("at an output scale of 2", "", False, 2)] $ \(label, entry, withInput, scale) -> do
      let seeded = "SIMULA_E2E_FIREFOX_PROFILE" `isInfixOf` label
          title = "gives the keyboard and the frames to Firefox, which fuzzel starts, " ++ label
      case (lacking, seeded, seed) of
        (Just reason, _, _) -> it title $ pendingWith reason
        (_, True, Nothing) -> it title $ pendingWith "SIMULA_E2E_FIREFOX_PROFILE is not set"
        _ ->
          aroundAll (\tests -> withSimulaHeadless [("SIMULA_DEBUG", "keys,inject-keys={directory}/keys.txt" ++ entry)] (Just (launcherConfiguration scale)) (\simula -> if withInput then withFcitx simula (tests simula) else tests simula)) $
            it title $ \simula -> withPageServer simula $ \port -> (`finally` stopFirefox simula) $ forM_ [1 .. launchCount] $ \round' -> reportingTheGame simula $ do
              let hits = runtimeDir simula </> "page.log"
                  profile = runtimeDir simula </> ("profile" ++ show round')
                  url = "http://127.0.0.1:" ++ show port ++ "/page.html?" ++ show round'
                  mark what = "/hit/" ++ show round' ++ "/" ++ what
              createDirectoryIfMissing True profile
              when seeded (forM_ seed (seedProfile profile))
              createDirectoryIfMissing True (runtimeDir simula </> "data" </> "applications")
              writeFile (runtimeDir simula </> "data" </> "applications" </> ("fxtest" ++ show round' ++ ".desktop")) $
                unlines ["[Desktop Entry]", "Type=Application", "Name=fxtest" ++ show round', "Exec=sh -c \"env MOZ_ENABLE_WAYLAND=1 firefox --no-remote --profile " ++ profile ++ " '" ++ url ++ "' >" ++ runtimeDir simula </> ("firefox" ++ show round' ++ ".log") ++ " 2>&1\""]
              typeKeys simula [[meta, keyP]]
              eventuallyLoggedWhere simula ("the launcher of round " ++ show round') $ \contents ->
                length (filter ("A surface of the layer shell: launcher" `isInfixOf`) (lines contents)) >= round'
              typeKeys simula (map (: []) [keyF, keyX, keyT, keyE, keyS, keyT, keyDigit round', keyEnter])
              -- The page has loaded, and has drawn frames
              eventuallyFileWhere 300 hits ("the page of round " ++ show round' ++ " loaded") (mark "loaded" `isInfixOf`)
              eventuallyFileWhere 150 hits "three frames" (\contents -> length (filter (mark "frame" `isInfixOf`) (lines contents)) >= 3)
              -- And it hears a key
              typeKeys simula [[keyA]]
              eventuallyFileWhere 150 hits "the key a" (mark "key-KeyA" `isInfixOf`)
              -- What the game took the windows as, told for whoever reads the run
              contents <- logOf simula
              let ways = [way | way <- ["as a DMA-BUF", "in shared memory"], way' <- [length (filter (isInfixOf way) (lines contents))], way' > 0]
              hPutStrLn stderr ("round " ++ show round' ++ " (" ++ label ++ "): windows " ++ unwords [way ++ " x" ++ show (length (filter (isInfixOf way) (lines contents))) | way <- ways])

  describe "the pointer in Firefox" $ do
    -- Firefox is started by a binding, as the left button is pressed and let go of by the game
    -- (button of SIMULA_DEBUG) once the pointer, which is the head, is over a window. The page
    -- tells the server when it hears the button.
    lacking <- runIO (maybe (missingTools ["firefox", "python3", "pkill"]) (pure . Just) missing)
    case lacking of
      Just reason -> it "gives the left button to Firefox" $ pendingWith reason
      Nothing -> do
        aroundAll (withSimulaHeadless [("SIMULA_DEBUG", "keys,inject-keys={directory}/keys.txt,button=3+5")] (Just directFirefoxConfiguration)) $
          it "gives the left button to wev" $ \simula -> (`finally` stopFirefox simula) $ reportingTheGame simula $ do
            let output = runtimeDir simula </> "wev.log"
            writeFile (runtimeDir simula </> "firefox-command") ("stdbuf -oL wev >" ++ output ++ " 2>&1")
            typeKeys simula [[meta, keyO]]
            eventuallyIn output "wl_keyboard] enter"
            eventuallyIn output "wl_pointer] enter"
            eventuallyIn output "wl_pointer] button: serial"
        forM_ [("while the head is still", "button=8+10"), ("while the head walks", "button=8+10,head-walk")] $ \(label, entry) ->
          aroundAll (withSimulaHeadless [("SIMULA_DEBUG", "keys,inject-keys={directory}/keys.txt," ++ entry)] (Just directFirefoxConfiguration)) $
            it ("gives the left button to Firefox " ++ label) $ \simula -> withPageServer simula $ \port -> (`finally` stopFirefox simula) $ reportingTheGame simula $ do
              let hits = runtimeDir simula </> "page.log"
                  profile = runtimeDir simula </> "profile1"
              createDirectoryIfMissing True profile
              writeFile (runtimeDir simula </> "firefox-command") ("env MOZ_ENABLE_WAYLAND=1 WAYLAND_DEBUG=1 firefox --no-remote --profile " ++ profile ++ " 'http://127.0.0.1:" ++ show port ++ "/page.html?1' >" ++ runtimeDir simula </> "firefox1.log" ++ " 2>&1")
              typeKeys simula [[meta, keyO]]
              eventuallyFileWhere 300 hits "the page loaded" ("/hit/1/loaded" `isInfixOf`)
              when ("head-walk" `isInfixOf` entry) $ eventuallyFileWhere 150 hits "the pointer moving" ("/hit/1/mousemove" `isInfixOf`)
              -- A head which walks may be off the window when the button goes down
              unless ("head-walk" `isInfixOf` entry) $ do
                eventuallyFileWhere 150 hits "the left button going down" ("/hit/1/mousedown" `isInfixOf`)
                eventuallyFileWhere 150 hits "the left button going up" ("/hit/1/mouseup" `isInfixOf`)
                threadDelay (500 * 1000)
                pageLog <- readFile hits
                hPutStrLn stderr ("events which the page heard of: " ++ show [takeWhile (/= ' ') (drop 11 rest) | line <- lines pageLog, (_, rest) <- take 1 (filter (("GET /hit/1/" `isPrefixOf`) . snd) [(0 :: Int, r) | r <- tails line]), not ("frame" `isPrefixOf` drop 11 rest)])

  describe "a click of the key binding" $ do
    -- Action.Click let go of the button in the instant it pressed it, which some pages do not take
    -- for a click (the buttons of YouTube and of Niconico did nothing for it): the button has to be held
    -- for a moment, as the button of a mouse is.
    lacking <- runIO (maybe (missingTools ["firefox", "python3", "pkill"]) (pure . Just) missing)
    case lacking of
      Just reason -> it "holds the button for a moment and hides the modifiers" $ pendingWith reason
      Nothing ->
        aroundAll (withSimulaHeadless [("SIMULA_DEBUG", "keys,inject-keys={directory}/keys.txt")] (Just clickingFirefoxConfiguration)) $
          it "holds the button for a moment and hides the modifiers" $ \simula -> withPageServer simula $ \port -> (`finally` stopFirefox simula) $ reportingTheGame simula $ do
            let hits = runtimeDir simula </> "page.log"
                profile = runtimeDir simula </> "profile1"
            createDirectoryIfMissing True profile
            writeFile (runtimeDir simula </> "firefox-command") ("env MOZ_ENABLE_WAYLAND=1 WAYLAND_DEBUG=1 firefox --no-remote --profile " ++ profile ++ " 'http://127.0.0.1:" ++ show port ++ "/page.html?1' >" ++ runtimeDir simula </> "firefox1.log" ++ " 2>&1")
            typeKeys simula [[meta, keyO]]
            eventuallyFileWhere 300 hits "the page loaded" ("/hit/1/loaded" `isInfixOf`)
            threadDelay (3 * 1000 * 1000)
            -- Meta stays down for a second, as it does under the finger of a person
            appendFile (runtimeDir simula </> "keys.txt") (unlines [show meta ++ " 1", show keyEnter ++ " 1", show keyEnter ++ " 0"])
            eventuallyFileWhere 150 hits "the click" ("/hit/1/click" `isInfixOf`)
            threadDelay (1000 * 1000)
            appendFile (runtimeDir simula </> "keys.txt") (show meta ++ " 0\n")
            threadDelay (300 * 1000)
            pageLog <- readFile hits
            -- a page does other things for a click with Meta (the buttons of YouTube and of Niconico did nothing)
            ("/hit/1/click-plain" `isInfixOf` pageLog) `shouldBe` True
            firefoxLog <- readFile (runtimeDir simula </> "firefox1.log")
            let buttons = [(read time :: Int, state) | line <- lines firefoxLog, "wl_pointer#" `isInfixOf` line, ".button(" `isInfixOf` line, not ("->" `isInfixOf` line), [_, time, "272", state] <- [lastFour (words (map (\c -> if c `elem` ",()" then ' ' else c) line))]]
                lastFour tokens = drop (length tokens - 4) tokens
                times pressed = [time | (time, state) <- buttons, state == (if pressed then "1" else "0")]
            case (times True, times False) of
              (down : _, up : _) -> (up - down) `shouldSatisfy` (>= 30)
              other -> expectationFailure ("the page did not hear both of the press and of the release: " ++ show other)

  describe "the screen of Firefox" $ do
    -- The keys of a client are heard, and what the client draws in answer has to be shown: with
    -- perf in SIMULA_DEBUG the game tells once a second how many frames of windows it showed. Ctrl+T
    -- opens a tab and Ctrl+W closes it, which Firefox draws again and again for a moment. This is
    -- the test of "Firefox hears the keys, and its screen does not change".
    seed <- runIO (lookupEnv "SIMULA_E2E_FIREFOX_PROFILE")
    -- The file of the configuration of the player, if SIMULA_E2E_USER_CONFIG names it: it is read, not changed
    userConfiguration <- runIO (lookupEnv "SIMULA_E2E_USER_CONFIG" >>= traverse readFile)
    -- SIMULA_E2E_SCALE is the output scale of the variant "at an output scale of 2", whose name does not change
    scaleOfVariant <- runIO (maybe 2 read <$> lookupEnv "SIMULA_E2E_SCALE")
    lacking <- runIO (maybe (missingTools ["firefox", "python3", "pkill"]) (pure . Just) missing)
    case lacking of
      Just reason -> it "shows what Firefox draws when it hears keys" $ pendingWith reason
      Nothing -> forM_ ([(" ", directFirefoxConfiguration, False), (" after Meta+M holds the window", grabbingFirefoxConfiguration, True), (" at an output scale of 2", scaledFirefoxConfiguration scaleOfVariant, False), (" started by fuzzel at an output scale of 2", launcherConfiguration 2, False)] ++ [(" with the profile of SIMULA_E2E_FIREFOX_PROFILE at an output scale of 2", scaledFirefoxConfiguration 2, False) | Just _ <- [seed]] ++ [(" started by fuzzel with the configuration of the player", text, False) | Just text <- [userConfiguration]]) $ \(label, configuration, grabbing) ->
        aroundAll (withSimulaHeadless [("SIMULA_DEBUG", "keys,perf,inject-keys={directory}/keys.txt,screenshot={directory}/shot")] (Just configuration)) $
          it ("shows what Firefox draws when it hears keys" ++ label) $ \simula -> withPageServer simula $ \port -> (`finally` stopFirefox simula) $ reportingTheGame simula $ do
            let hits = runtimeDir simula </> "page.log"
                profile = runtimeDir simula </> "profile1"
            createDirectoryIfMissing True profile
            when (any (`isInfixOf` label) ["SIMULA_E2E_FIREFOX_PROFILE", "configuration of the player"]) (forM_ seed (seedProfile profile))
            -- SIMULA_E2E_FCITX starts fcitx5, an input method of the display, before Firefox (it ends by itself)
            usesFcitx <- isJust <$> lookupEnv "SIMULA_E2E_FCITX"
            let imStart = if usesFcitx then "XDG_CONFIG_HOME=" ++ runtimeDir simula </> "fcitx-config" ++ " timeout 90 fcitx5 >" ++ runtimeDir simula </> "fcitx.log" ++ " 2>&1 & sleep 3; " else ""
            writeFile (runtimeDir simula </> "firefox-command") (imStart ++ "env MOZ_ENABLE_WAYLAND=1 WAYLAND_DEBUG=1 firefox --no-remote --profile " ++ profile ++ " 'http://127.0.0.1:" ++ show port ++ "/page.html?1' >" ++ runtimeDir simula </> "firefox1.log" ++ " 2>&1")
            if "fuzzel" `isInfixOf` label
              then do
                createDirectoryIfMissing True (runtimeDir simula </> "data" </> "applications")
                writeFile (runtimeDir simula </> "data" </> "applications" </> "fxtest1.desktop") $
                  unlines ["[Desktop Entry]", "Type=Application", "Name=fxtest1", "Exec=sh -c \"env MOZ_ENABLE_WAYLAND=1 WAYLAND_DEBUG=1 firefox --no-remote --profile " ++ profile ++ " 'http://127.0.0.1:" ++ show port ++ "/page.html?1' >" ++ runtimeDir simula </> "firefox1.log" ++ " 2>&1\""]
                typeKeys simula [[meta, keyP]]
                eventuallyLoggedWhere simula "the launcher" $ \contents -> "A surface of the layer shell: launcher" `isInfixOf` contents
                typeKeys simula (map (: []) [keyF, keyX, keyT, keyE, keyS, keyT, keyDigit 1, keyEnter])
              else typeKeys simula [[meta, keyO]]
            eventuallyFileWhere 300 hits "the page loaded" ("/hit/1/loaded" `isInfixOf`)
            -- Let what the start draws settle, then count from here
            threadDelay (3 * 1000 * 1000)
            when grabbing $ typeKeys simula [[meta, keyM]] >> threadDelay (1000 * 1000)
            before <- length . presentsOf <$> logOf simula
            -- SIMULA_E2E_BURSTS repeats the keys, to see a window which is used for a long time
            bursts <- maybe 1 read <$> lookupEnv "SIMULA_E2E_BURSTS"
            perBurst <- replicateM bursts $ do
              mark <- length . presentsOf <$> logOf simula
              forM_ [1 .. 5 :: Int] $ \_ -> typeKeys simula [[ctrl, keyT]] >> threadDelay (400 * 1000)
              forM_ [1 .. 5 :: Int] $ \_ -> typeKeys simula [[ctrl, keyW]] >> threadDelay (400 * 1000)
              threadDelay (2 * 1000 * 1000)
              sum . drop mark . presentsOf <$> logOf simula
            when (bursts > 1) $ hPutStrLn stderr ("frames of windows shown in every burst of keys: " ++ show perBurst)
            shown <- drop before . presentsOf <$> logOf simula
            logText <- logOf simula
            mapM_ (hPutStrLn stderr) (filter (\line -> "[VR]" `isInfixOf` line || "[PERF]" `isInfixOf` line || "[WAYLAND] Window" `isInfixOf` line) (lines logText))
            when (usesFcitx && not ("fuzzel" `isInfixOf` label)) $ do
              fcitxLog <- readFile (runtimeDir simula </> "fcitx.log")
              hPutStrLn stderr ("fcitx5 said: " ++ show (take 600 fcitxLog))
              mapM_ (hPutStrLn stderr) (filter (\line -> "nput method" `isInfixOf` line || "IME" `isInfixOf` line) (lines logText))
            firefoxLog <- readFile (runtimeDir simula </> "firefox1.log")
            hPutStrLn stderr ("keys which Firefox was told of: " ++ show (length (filter (\line -> "wl_keyboard#" `isInfixOf` line && ".key(" `isInfixOf` line) (lines firefoxLog))))
            hPutStrLn stderr ("frames of windows shown in every second after the keys" ++ label ++ ": " ++ show shown)
            sum shown `shouldSatisfy` (>= 50)

  describe "a page of the net in Firefox" $ do
    -- SIMULA_E2E_URL is a page to open in Firefox, which is clicked at the middle of the view by the game
    -- (button of SIMULA_DEBUG) after a while; the pictures of the game (screenshot) show what happens,
    -- and SIMULA_E2E_KEEP_PICTURES keeps them. Only for a look by hand, so it has no expectations.
    address <- runIO (lookupEnv "SIMULA_E2E_URL")
    seedForNet <- runIO (lookupEnv "SIMULA_E2E_FIREFOX_PROFILE")
    -- SIMULA_E2E_CLICK=key clicks with the binding Meta+Enter (Action.Click, which lets go at once), else the game holds the button for a tenth of a second
    clickWithKey <- runIO (isJust <$> lookupEnv "SIMULA_E2E_CLICK")
    -- SIMULA_E2E_HOLD_END is the second at which the game lets go of the button, which goes down at 30
    holdEnd <- runIO (fromMaybe "30.1" <$> lookupEnv "SIMULA_E2E_HOLD_END")
    lacking <- runIO (maybe (missingTools ["firefox"]) (pure . Just) missing)
    case (address, lacking) of
      (Nothing, _) -> it "opens the page of SIMULA_E2E_URL" $ pendingWith "SIMULA_E2E_URL is not set"
      (_, Just reason) -> it "opens the page of SIMULA_E2E_URL" $ pendingWith reason
      (Just url, Nothing) ->
        aroundAll (withSimulaHeadless [("SIMULA_DEBUG", "keys,perf,inject-keys={directory}/keys.txt,screenshot={directory}/shot" ++ (if clickWithKey then "" else ",button=30+" ++ holdEnd))] (Just (if clickWithKey then clickingFirefoxConfiguration else scaledFirefoxConfiguration 2))) $
          it "opens the page of SIMULA_E2E_URL" $ \simula -> (`finally` stopFirefox simula) $ reportingTheGame simula $ do
            let profile = runtimeDir simula </> "profile1"
            createDirectoryIfMissing True profile
            forM_ seedForNet (seedProfile profile)
            writeFile (runtimeDir simula </> "firefox-command") ("env MOZ_ENABLE_WAYLAND=1 WAYLAND_DEBUG=1 firefox --no-remote --profile " ++ profile ++ " '" ++ url ++ "' >" ++ runtimeDir simula </> "firefox1.log" ++ " 2>&1")
            typeKeys simula [[meta, keyO]]
            if clickWithKey then threadDelay (30 * 1000 * 1000) >> typeKeys simula [[meta, keyEnter]] >> threadDelay (20 * 1000 * 1000) else threadDelay (50 * 1000 * 1000)
            firefoxLog <- readFile (runtimeDir simula </> "firefox1.log")
            hPutStrLn stderr "titles and buttons which Firefox was told of:"
            mapM_ (hPutStrLn stderr . take 160) [line | line <- lines firefoxLog, "set_title" `isInfixOf` line || ("wl_pointer#" `isInfixOf` line && ".button(" `isInfixOf` line)]

  describe "a Firefox which is started again and again" $ do
    -- Firefox is started again and again, with a page which changes its color every frame. Every start
    -- is a window to be shown: with perf in SIMULA_DEBUG the game tells how many frames of windows it
    -- showed each second. (A page which animates with CSS stops being redrawn by Firefox about two
    -- seconds after the start, under cage as well, so the page is drawn by a script.)
    lacking <- runIO (maybe (missingTools ["firefox", "timeout"]) (pure . Just) missing)
    case lacking of
      Just reason -> it "shows what every start of Firefox draws" $ pendingWith reason
      Nothing ->
        aroundAll (withSimulaHeadless [("SIMULA_DEBUG", "keys,perf,inject-keys={directory}/keys.txt")] (Just (scaledFirefoxConfiguration 2))) $
          it "shows what every start of Firefox draws" $ \simula -> (`finally` stopFirefox simula) $ reportingTheGame simula $ do
            let animation = runtimeDir simula </> "anim.html"
            writeFile animation "<!doctype html><body style=\"margin:0\"><script>function f(t){document.body.style.background='hsl('+(t/10%360)+',80%,50%)';requestAnimationFrame(f)}requestAnimationFrame(f)</script></body>"
            series <- forM [1 .. 4 :: Int] $ \launch -> do
              writeFile (runtimeDir simula </> "firefox-command") $
                "dir=$(mktemp -d " ++ runtimeDir simula </> "profileXXXXXX" ++ "); timeout -s TERM 8 env MOZ_ENABLE_WAYLAND=1 WAYLAND_DEBUG=1 firefox --no-remote --profile \"$dir\" \"file://" ++ animation ++ "\" >" ++ runtimeDir simula </> ("firefox" ++ show launch ++ ".log") ++ " 2>&1; rm -rf \"$dir\""
              before <- length . presentsOf <$> logOf simula
              typeKeys simula [[meta, keyO]]
              threadDelay (11 * 1000 * 1000)
              shown <- drop before . presentsOf <$> logOf simula
              hPutStrLn stderr ("frames of windows shown in every second after the start " ++ show launch ++ ": " ++ show shown)
              pure shown
            -- Each start is shown in more than the first seconds
            forM_ series $ \shown -> length (filter (> 0) shown) `shouldSatisfy` (>= 5)

  describe "an input method" $ do
    -- fcitx5 is the input method, foot the client with a text field, and the keys are typed into
    -- cage, which the game runs under, by a script (e2e/type_keys.py): cage has no keyboard
    lacking <- runIO (maybe missingInputMethod (pure . Just) missing)
    case lacking of
      Just reason -> do
        it "gives the keys which it does not use back to the client" $ pendingWith reason
        it "puts the text which it commits in the text field" $ pendingWith reason
      Nothing ->
        aroundAll withInputMethod $ do
          it "gives the keys which it does not use back to the client" $ \simula ->
            typedInto simula ["h", "e", "l", "l", "o", "enter"] >>= (`shouldBe` "hello\n")
          -- The module of Unicode of fcitx5 turns what is typed after Control, Alt, Shift and U
          -- into a character, and commits it (commit_string) when Enter chooses it
          it "puts the text which it commits in the text field" $ \simula -> do
            typed <- typedInto simula ["ctrl+alt+shift+u", "3", "0", "4", "2", "enter", "enter"]
            typed `shouldSatisfy` \case [character, '\n'] -> character > '\x7f'; _ -> False

  describe "the windows of X11 clients" $ do
    -- The X server of Simula (Xwayland) and a client of it are needed besides what the rest needs
    lacking <- runIO (maybe (missingX11 missing) (pure . Just) missing)
    -- A client of our own, which opens a managed window of the type it is told
    typeClient <- runIO buildX11TypeClient
    case lacking of
      Just reason -> do
        it "shows the window of an X11 client" $ pendingWith reason
        it "serves no X11 client when _xwayland is off" $ pendingWith reason
        it "starts the window of an X11 client at the size of the configuration" $ pendingWith reason
        it "leaves the size of the window of an X11 client to it without the configuration" $ pendingWith reason
        it "puts a managed window whose type is a popup on its window" $ pendingWith reason
        it "leaves a dialog in front of the player, as a window" $ pendingWith reason
        it "pastes in an X11 client the text which a Wayland client copied" $ pendingWith reason
        it "pastes in a Wayland client the text which an X11 client copied" $ pendingWith reason
      Nothing -> do
        aroundAll withSimula $
          it "shows the window of an X11 client" $ \simula -> do
            display <- x11Display simula
            withX11Client simula display $ do
              eventuallyLogged simula "[XWAYLAND] The X server is running"
              eventuallyLogged simula "is an X11 window"
              -- The window is shown with what the client drew, which Xwayland hands over as a DMA-BUF
              -- if the GPU takes it, and in shared memory if not
              eventuallyLoggedWhere simula "a window with pixels of the X11 client" $ \contents ->
                any (\line -> "[WAYLAND] Window " `isPrefixOf` line && any (`isInfixOf` line) [" pixels as a DMA-BUF", " pixels in shared memory"]) (lines contents)
        aroundAll withSimula $ do
          -- The X server starts when the first client connects, and its window manager takes
          -- the selections a moment later; a copy is looked at for a while before it is given up on
          it "pastes in an X11 client the text which a Wayland client copied" $ \simula -> do
            display <- x11Display simula
            withX11Server simula display $ do
              copy simula "from a Wayland client"
              eventuallyPastes (x11Paste simula display) "from a Wayland client"
          it "pastes in a Wayland client the text which an X11 client copied" $ \simula -> do
            display <- x11Display simula
            withX11Server simula display $ do
              eventuallyCarried (x11Copy simula display "from an X11 client") (paste simula) "from an X11 client"
          it "keeps the characters which are not ASCII between the two" $ \simula -> do
            display <- x11Display simula
            withX11Server simula display $ do
              eventuallyCarried (x11Copy simula display "日本語 ünï") (paste simula) "日本語 ünï"
              copy simula "ça va ✓"
              eventuallyPastes (x11Paste simula display) "ça va ✓"
        aroundAll (withSimulaConfigured (Just resolutionConfiguration)) $
          it "starts the window of an X11 client at the size of the configuration" $ \simula -> do
            display <- x11Display simula
            withX11Client simula display $ do
              eventuallyLogged simula "is asked to start at 800 by 600"
              -- The X server has the window at that size, not at the one its client chose
              eventuallyX11Windows simula display "800x600"
        aroundAll withSimula $
          it "leaves the size of the window of an X11 client to it without the configuration" $ \simula -> do
            display <- x11Display simula
            withX11Client simula display $ do
              eventuallyLogged simula "is an X11 window"
              logOf simula >>= (`shouldNotSatisfy` ("is asked to start at" `isInfixOf`))
              -- It stays at the size its client chose
              eventuallyX11Windows simula display "xmessage"
              tree <- x11Windows simula display
              tree `shouldNotSatisfy` ("800x600" `isInfixOf`)
        case typeClient of
          Left reason -> do
            it "puts a managed window whose type is a popup on its window" $ pendingWith reason
            it "leaves a dialog in front of the player, as a window" $ pendingWith reason
          Right client -> do
            aroundAll withSimula $
              it "puts a managed window whose type is a popup on its window" $ \simula -> do
                display <- x11Display simula
                withX11Client simula display $ do
                  eventuallyLogged simula "is an X11 window \"Xmessage\""
                  withX11Program simula display client ["popup"] $
                    eventuallyLoggedWhere simula "a popup by its type, on the window of the first client" $ \contents ->
                      any (\line -> "\"typeclient\"" `isInfixOf` line && ", a popup by its type" `isInfixOf` line && ", on window " `isInfixOf` line) (lines contents)
            aroundAll withSimula $
              it "leaves a dialog in front of the player, as a window" $ \simula -> do
                display <- x11Display simula
                withX11Client simula display $ do
                  eventuallyLogged simula "is an X11 window \"Xmessage\""
                  withX11Program simula display client ["dialog"] $ do
                    eventuallyLogged simula "is an X11 window \"typeclient\""
                    contents <- logOf simula
                    let lines' = [line | line <- lines contents, "\"typeclient\"" `isInfixOf` line, "is an X11 window" `isInfixOf` line]
                    lines' `shouldNotSatisfy` null
                    forM_ lines' $ \line -> do
                      line `shouldNotSatisfy` (", a popup by its type" `isInfixOf`)
                      line `shouldNotSatisfy` (", on window " `isInfixOf`)
        aroundAll (withSimulaConfigured (Just xwaylandOffConfiguration)) $
          it "serves no X11 client when _xwayland is off" $ \simula -> do
            eventuallyLogged simula "[XWAYLAND] _xwayland is off in the configuration"
            logOf simula >>= (`shouldNotSatisfy` ("X11 clients are served on" `isInfixOf`))

-- | A configuration file which turns the X server off.
xwaylandOffConfiguration :: String
xwaylandOffConfiguration =
  unlines
    [ "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_SLASH\", _keyAction = Action.Shell \"foot\" } ]",
      ", _xwayland = False",
      "}"
    ]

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

-- | A configuration file with the field which the test of the scale is about.
scaleConfiguration :: String
scaleConfiguration =
  unlines
    [ "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_SLASH\", _keyAction = Action.Shell \"foot\" } ]",
      ", _defaultWindowScale = 2.0",
      "}"
    ]

-- | A configuration file with the one field which the test is about. The unions are the
-- ones which Simula defines for the file.
resolutionConfiguration :: String
resolutionConfiguration =
  unlines
    [ "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_SLASH\", _keyAction = Action.Shell \"foot\" } ]",
      ", _defaultWindowResolution = Some { _width = 800, _height = 600 }",
      "}"
    ]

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

-- | Runs the action once the X server of Simula is running, which a client has to start.
withX11Server :: Simula -> String -> IO a -> IO a
withX11Server simula display action =
  withX11Client simula display (eventuallyLogged simula "[XWAYLAND] The X server is running" >> action)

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

-- Input methods -------------------------------------------------------------------------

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

-- What is needed ---------------------------------------------------------------------

-- | Builds the client of the tests of drag and drop (@DndClient.hsc@), which needs hsc2hs and ghc,
-- the scanner of Wayland and its protocols; or says what it lacks.
buildDndClient :: IO (Either String FilePath)
buildDndClient = do
  built <- try buildDndClient'
  pure $ case built of
    Right result -> result
    Left (failure :: SomeException) -> Left ("the client of the tests of drag and drop could not be built: " ++ show failure)

buildDndClient' :: IO (Either String FilePath)
buildDndClient' = do
  tools <- mapM (\tool -> (,) tool <$> findExecutable tool) ["ghc", "hsc2hs", "pkg-config", "wayland-scanner"]
  case [tool | (tool, Nothing) <- tools] of
    absent@(_ : _) -> pure (Left ("not found: " ++ unwords absent ++ " (enter the development shell)"))
    [] -> do
      temporary <- getTemporaryDirectory
      -- Out of the repository, which may not be written (the sandbox of Nix)
      let directory = temporary </> "simula-e2e-dnd-client"
      createDirectoryIfMissing True directory
      (code, protocols, _) <- readProcessWithExitCode "pkg-config" ["--variable=pkgdatadir", "wayland-protocols"] ""
      let xml = filter (/= '\n') protocols </> "stable" </> "xdg-shell" </> "xdg-shell.xml"
      found <- doesFileExist xml
      if code /= ExitSuccess || not found
        then pure (Left "the protocols of Wayland (wayland-protocols) were not found")
        else do
          (header, _, _) <- readProcessWithExitCode "wayland-scanner" ["client-header", xml, directory </> "xdg-shell-client-protocol.h"] ""
          (glue, _, _) <- readProcessWithExitCode "wayland-scanner" ["private-code", xml, directory </> "xdg-shell-protocol.c"] ""
          if header /= ExitSuccess || glue /= ExitSuccess
            then pure (Left "wayland-scanner failed on xdg-shell.xml")
            else buildHaskellClient directory "DndClient" "wayland-client" [directory </> "xdg-shell-protocol.c"]

-- | Builds the client of the tests of the types of X11 windows (@X11TypeClient.hsc@), which needs hsc2hs
-- and ghc and xcb; or says what it lacks.
buildX11TypeClient :: IO (Either String FilePath)
buildX11TypeClient = do
  built <- try $ do
    tools <- mapM (\tool -> (,) tool <$> findExecutable tool) ["ghc", "hsc2hs", "pkg-config"]
    case [tool | (tool, Nothing) <- tools] of
      absent@(_ : _) -> pure (Left ("not found: " ++ unwords absent ++ " (enter the development shell)"))
      [] -> do
        temporary <- getTemporaryDirectory
        let directory = temporary </> "simula-e2e-x11-type-client"
        createDirectoryIfMissing True directory
        buildHaskellClient directory "X11TypeClient" "xcb" []
  pure $ case built of
    Right result -> result
    Left (failure :: SomeException) -> Left ("the client of the tests of X11 windows could not be built: " ++ show failure)

-- | Makes @e2e/<name>.hsc@ into a program in the directory: hsc2hs reads the layouts of the structs from
-- the headers of the library (which pkg-config finds), and ghc compiles the result with the C files, if there
-- are any, and links the library. The directory is on the path of the headers, for what the scanner made
-- in it. The package environment of the user is left out, so that only the libraries of ghc are seen.
buildHaskellClient :: FilePath -> String -> String -> [FilePath] -> IO (Either String FilePath)
buildHaskellClient directory name library cSources = do
  root <- repositoryRoot
  (_, cflags, _) <- readProcessWithExitCode "pkg-config" ["--cflags", library] ""
  (_, libs, _) <- readProcessWithExitCode "pkg-config" ["--libs", library] ""
  let flags = words cflags ++ ["-I" ++ directory]
      generated = directory </> (name ++ ".hs")
      client = directory </> name
  (preprocessed, _, preprocessError) <-
    readProcessWithExitCode "hsc2hs" (["--cflag=" ++ flag | flag <- flags] ++ [root </> "haskell" </> "simula" </> "e2e" </> (name ++ ".hsc"), "-o", generated]) ""
  if preprocessed /= ExitSuccess
    then pure (Left ("hsc2hs failed on " ++ name ++ ": " ++ preprocessError))
    else do
      (compiled, _, err) <-
        readProcessWithExitCode "ghc" (["-package-env", "-", "-O0", "-outputdir", directory </> "objects", generated] ++ cSources ++ ["-o", client, "-optc-Wno-discarded-qualifiers"] ++ ["-optc" ++ flag | flag <- flags] ++ ["-optl" ++ flag | flag <- words libs]) ""
      pure $
        if compiled == ExitSuccess
          then Right client
          else Left ("the client " ++ name ++ " did not build: " ++ err)

-- | Runs the client of drag and drop while the action runs, and gives the action what it has said so
-- far (the latest line first).
withDndClient :: Simula -> FilePath -> [String] -> (IORef [String] -> IO a) -> IO a
withDndClient simula client arguments action = do
  environment <- clientEnvironment simula
  nowhere <- openFile "/dev/null" ReadWriteMode
  said <- newIORef []
  bracket
    (createProcess (proc client arguments) {env = Just environment, std_in = UseHandle nowhere, std_out = CreatePipe, std_err = UseHandle nowhere})
    (\(_, _, _, handle) -> terminateProcess handle >> void (waitForProcess handle))
    ( \(_, out, _, _) -> do
        forM_ out $ \h -> void . forkIO $ do
          let go = do
                finished <- hIsEOF h
                unless finished $ do
                  line <- hGetLine h
                  atomicModifyIORef' said (\old -> (line : old, ()))
                  go
          go
        action said
    )

-- | Waits until the client of drag and drop has said the line.
eventuallyOutput :: IORef [String] -> String -> Expectation
eventuallyOutput said line = go (100 :: Int)
  where
    go n = do
      lines' <- readIORef said
      if line `elem` lines'
        then pure ()
        else
          if n == 0
            then expectationFailure ("the client did not say " ++ show line ++ "; it said " ++ show (reverse lines'))
            else threadDelay (200 * 1000) >> go (n - 1)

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

-- The launcher and the keys ------------------------------------------------------------

-- | Whether fuzzel and wev are there.
missingLauncher :: IO (Maybe String)
missingLauncher = missingTools ["fuzzel", "wev"]

-- | What of the programs is not found.
missingTools :: [String] -> IO (Maybe String)
missingTools wanted = do
  tools <- mapM (\tool -> (,) tool <$> findExecutable tool) wanted
  pure $ case [tool | (tool, Nothing) <- tools] of
    [] -> Nothing
    absent -> Just ("not found: " ++ unwords absent)

-- | A binding which starts fuzzel, which is not among the ones the game has from the start.
launcherConfiguration :: Int -> String
launcherConfiguration scale =
  unlines
    [ "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_P\", _keyAction = Action.Shell \"fuzzel\" } ]",
      ", _outputScale = " ++ show scale,
      "}"
    ]

-- | A binding of Meta+O which starts the command that the test wrote in the file firefox-command
-- of its directory (the port of the server is not known before the game starts).
directFirefoxConfiguration :: String
directFirefoxConfiguration =
  unlines
    [ "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_O\", _keyAction = Action.Shell \"sh \\\"$XDG_RUNTIME_DIR/firefox-command\\\"\" } ] }"
    ]

-- | The same as 'scaledFirefoxConfiguration' 2, with Meta+Enter to click the left button and let go of it at once.
clickingFirefoxConfiguration :: String
clickingFirefoxConfiguration =
  unlines
    [ "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_O\", _keyAction = Action.Shell \"sh \\\"$XDG_RUNTIME_DIR/firefox-command\\\"\" }, { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_ENTER\", _keyAction = Action.Click Button.Left } ]",
      ", _outputScale = 2",
      "}"
    ]

-- | The same as 'directFirefoxConfiguration', at the scale of the output.
scaledFirefoxConfiguration :: Int -> String
scaledFirefoxConfiguration scale =
  unlines
    [ "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_O\", _keyAction = Action.Shell \"sh \\\"$XDG_RUNTIME_DIR/firefox-command\\\"\" } ]",
      ", _outputScale = " ++ show scale,
      "}"
    ]

-- | The same, with Meta+M besides, which holds the window under the pointer.
grabbingFirefoxConfiguration :: String
grabbingFirefoxConfiguration =
  unlines
    [ "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_O\", _keyAction = Action.Shell \"sh \\\"$XDG_RUNTIME_DIR/firefox-command\\\"\" }, { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_M\", _keyAction = Action.MoveWindow } ] }"
    ]

-- | The entry of the applications which fuzzel finds in XDG_DATA_HOME: wev, which writes what it
-- hears to the file, a line at a time (fuzzel gives the program no output of its own).
wevEntry :: Int -> FilePath -> String
wevEntry number output = unlines ["[Desktop Entry]", "Type=Application", "Name=wevtest" ++ show number, "Exec=sh -c \"stdbuf -oL wev >" ++ output ++ " 2>&1\""]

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

-- | The codes of @linux/input-event-codes.h@.
meta, ctrl, keyM, keyP, keyO, keyW, keyE, keyV, keyT, keyS, keyA, keyEnter :: Int
meta = 125
ctrl = 29
keyM = 50
keyP = 25
keyO = 24
keyW = 17
keyE = 18
keyV = 47
keyT = 20
keyS = 31
keyA = 30
keyEnter = 28

-- | How many times a launcher starts a client in a row.
launches :: Int
launches = 5

-- | The code of the key of a digit from 1 to 9.
keyDigit :: Int -> Int
keyDigit n = n + 1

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

keyF, keyX :: Int
keyF = 33
keyX = 45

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

-- | Types the chords, one after the other: the keys of a chord go down in order, and up in the
-- opposite order. The game takes the lines which are added to its file.
typeKeys :: Simula -> [[Int]] -> IO ()
typeKeys simula chords = do
  appendFile (runtimeDir simula </> "keys.txt") (concatMap chord chords)
  threadDelay (300 * 1000)
  where
    chord keys = unlines ([show k ++ " 1" | k <- keys] ++ [show k ++ " 0" | k <- reverse keys])

-- Running the game --------------------------------------------------------------------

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
