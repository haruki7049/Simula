-- | A client which a launcher (fuzzel) starts.
module Simula.E2E.LauncherSpec (spec) where

import Control.Monad (forM_)
import Data.List (isInfixOf)
import Simula.E2E.Configurations (launcherConfiguration)
import Simula.E2E.Game (Simula (..), eventuallyIn, eventuallyLoggedWhere, needs, runningIn, withSimulaHeadless)
import Simula.E2E.Keys (keyA, keyDigit, keyE, keyEnter, keyP, keyS, keyT, keyV, keyW, meta, typeKeys)
import Simula.E2E.Launcher (launches, missingLauncher, wevEntry)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Hspec (Spec, describe, it, runIO)

-- | The tests, given what the tests of the game lack, if they lack something.
spec :: Maybe String -> Spec
spec missing =
  describe "a client which a launcher starts" $ do
    -- The game runs as on a tty, with nothing under it, and the keys are given by the game's own
    -- file (inject-keys of SIMULA_DEBUG). fuzzel is the launcher, which a binding of Meta+P starts,
    -- and the client is wev, which tells in the log what it hears: where the keyboard focus goes
    -- and which keys arrive.
    lacking <- runIO (maybe missingLauncher (pure . Just) missing)
    runningIn (withSimulaHeadless [("SIMULA_DEBUG", "keys,inject-keys={directory}/keys.txt")] (Just (launcherConfiguration 1)) <$ needs lacking) $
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
