-- | Firefox in the game: started by the launcher and by a binding, its keys, its pointer and
-- what it draws.
module Simula.E2E.FirefoxSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (finally)
import Control.Monad (forM, forM_, replicateM, unless, when)
import Data.List (isInfixOf, isPrefixOf, tails)
import Data.Maybe (fromMaybe, isJust)
import Simula.E2E.Configurations (clickingFirefoxConfiguration, directFirefoxConfiguration, grabbingFirefoxConfiguration, launcherConfiguration, scaledFirefoxConfiguration)
import Simula.E2E.Firefox (launchesFromEnvironment, presentsOf, reportingTheGame, seedProfile, stopFirefox, withPageServer)
import Simula.E2E.Game (Simula (..), alongWith, eventuallyFileWhere, eventuallyIn, eventuallyLoggedWhere, logOf, missingTools, needs, runningIn, withSimulaHeadless)
import Simula.E2E.InputMethod (withFcitx)
import Simula.E2E.Keys (ctrl, keyA, keyDigit, keyE, keyEnter, keyF, keyM, keyO, keyP, keyS, keyT, keyW, keyX, meta, typeKeys)
import System.Directory (createDirectoryIfMissing)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import Test.Hspec (Spec, describe, expectationFailure, it, runIO, shouldBe, shouldSatisfy)

-- | The tests, given what the tests of the game lack, if they lack something.
spec :: Maybe String -> Spec
spec missing = do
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
          unseeded = if seeded && null seed then Left "SIMULA_E2E_FIREFOX_PROFILE is not set" else Right ()
          game tests = withSimulaHeadless [("SIMULA_DEBUG", "keys,inject-keys={directory}/keys.txt" ++ entry)] (Just (launcherConfiguration scale)) (\simula -> if withInput then withFcitx simula (tests simula) else tests simula)
      runningIn (needs lacking >> unseeded >> Right game) $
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
    runningIn (withSimulaHeadless [("SIMULA_DEBUG", "keys,inject-keys={directory}/keys.txt,button=3+5")] (Just directFirefoxConfiguration) <$ needs lacking) $
      it "gives the left button to wev" $ \simula -> (`finally` stopFirefox simula) $ reportingTheGame simula $ do
        let output = runtimeDir simula </> "wev.log"
        writeFile (runtimeDir simula </> "firefox-command") ("stdbuf -oL wev >" ++ output ++ " 2>&1")
        typeKeys simula [[meta, keyO]]
        eventuallyIn output "wl_keyboard] enter"
        eventuallyIn output "wl_pointer] enter"
        eventuallyIn output "wl_pointer] button: serial"
    forM_ [("while the head is still", "button=8+10"), ("while the head walks", "button=8+10,head-walk")] $ \(label, entry) ->
      runningIn (withSimulaHeadless [("SIMULA_DEBUG", "keys,inject-keys={directory}/keys.txt," ++ entry)] (Just directFirefoxConfiguration) <$ needs lacking) $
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
    runningIn (withSimulaHeadless [("SIMULA_DEBUG", "keys,inject-keys={directory}/keys.txt")] (Just clickingFirefoxConfiguration) <$ needs lacking) $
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
    -- the test of "Firefox hears the keys, and its screen does not change". How many frames that
    -- makes depends on how fast the machine is, so they are not counted: after every key a frame has
    -- to be shown, and the title says that the tabs were opened and closed.
    seed <- runIO (lookupEnv "SIMULA_E2E_FIREFOX_PROFILE")
    -- The file of the configuration of the player, if SIMULA_E2E_USER_CONFIG names it: it is read, not changed
    userConfiguration <- runIO (lookupEnv "SIMULA_E2E_USER_CONFIG" >>= traverse readFile)
    -- SIMULA_E2E_SCALE is the output scale of the variant "at an output scale of 2", whose name does not change
    scaleOfVariant <- runIO (maybe 2 read <$> lookupEnv "SIMULA_E2E_SCALE")
    lacking <- runIO (maybe (missingTools ["firefox", "python3", "pkill"]) (pure . Just) missing)
    forM_ ([(" ", directFirefoxConfiguration, False), (" after Meta+M holds the window", grabbingFirefoxConfiguration, True), (" at an output scale of 2", scaledFirefoxConfiguration scaleOfVariant, False), (" started by fuzzel at an output scale of 2", launcherConfiguration 2, False)] ++ [(" with the profile of SIMULA_E2E_FIREFOX_PROFILE at an output scale of 2", scaledFirefoxConfiguration 2, False) | Just _ <- [seed]] ++ [(" started by fuzzel with the configuration of the player", text, False) | Just text <- [userConfiguration]]) $ \(label, configuration, grabbing) ->
      runningIn (withSimulaHeadless [("SIMULA_DEBUG", "keys,perf,inject-keys={directory}/keys.txt,screenshot={directory}/shot")] (Just configuration) <$ needs lacking) $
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
            let firefoxOutput = runtimeDir simula </> "firefox1.log"
            pageTitle <- lastTitleIn firefoxOutput
            forM_ [1 .. 5 :: Int] $ \n -> showsAfter simula ("Ctrl+T, number " ++ show n) [ctrl, keyT]
            eventuallyFileWhere 100 firefoxOutput "the title of a new tab" ((/= pageTitle) . lastTitle)
            tabTitle <- lastTitleIn firefoxOutput
            forM_ [1 .. 5 :: Int] $ \n -> showsAfter simula ("Ctrl+W, number " ++ show n) [ctrl, keyW]
            -- Not the title of the page: a new profile may have a tab of Firefox itself beside it
            eventuallyFileWhere 100 firefoxOutput "the title of a tab which was there before" ((/= tabTitle) . lastTitle)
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
    let game = withSimulaHeadless [("SIMULA_DEBUG", "keys,perf,inject-keys={directory}/keys.txt,screenshot={directory}/shot" ++ (if clickWithKey then "" else ",button=30+" ++ holdEnd))] (Just (if clickWithKey then clickingFirefoxConfiguration else scaledFirefoxConfiguration 2))
    runningIn ((`alongWith` game) <$> maybe (Left "SIMULA_E2E_URL is not set") Right address <* needs lacking) $
      it "opens the page of SIMULA_E2E_URL" $ \(simula, url) -> (`finally` stopFirefox simula) $ reportingTheGame simula $ do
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
    runningIn (withSimulaHeadless [("SIMULA_DEBUG", "keys,perf,inject-keys={directory}/keys.txt")] (Just (scaledFirefoxConfiguration 2)) <$ needs lacking) $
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

-- | Types the chord, and waits until the game has shown a frame of a window since. The game tells of
-- its frames once a second, so the first second may have frames from before the chord: a screen
-- which stops is found by the next chord at the latest.
showsAfter :: Simula -> String -> [Int] -> IO ()
showsAfter simula name chord = do
  before <- length . presentsOf <$> logOf simula
  typeKeys simula [chord]
  eventuallyLoggedWhere simula ("a frame of a window after " ++ name) (any (> 0) . drop before . presentsOf)

-- | The last title in the file now. The file is read at once: read lazily, it would be read after the
-- keys which are to change the title.
lastTitleIn :: FilePath -> IO (Maybe String)
lastTitleIn path = readFile path >>= \contents -> length contents `seq` pure (lastTitle contents)

-- | The last title which Firefox gave its window, in its log with WAYLAND_DEBUG.
lastTitle :: String -> Maybe String
lastTitle contents = case [title | line <- lines contents, title <- take 1 (filter ("set_title(" `isPrefixOf`) (tails line))] of
  [] -> Nothing
  titles -> Just (last titles)
