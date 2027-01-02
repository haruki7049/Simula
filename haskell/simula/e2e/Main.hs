-- | End-to-end tests: the game runs for real, as a client of a compositor which has no screen
-- (cage on the headless backend of wlroots), and the real clients of wl-clipboard talk to the
-- compositor of Simula.
--
-- Everything which is needed (the tools, Vulkan with a software driver, the plugin which `just
-- build` installs) is looked for first, and a test which lacks something is skipped with the
-- reason, so that `cabal test` passes on a machine which has no GPU or no desktop tools.
module Main (main) where

import Simula.E2E.ClipboardSpec qualified as ClipboardSpec
import Simula.E2E.DragAndDropSpec qualified as DragAndDropSpec
import Simula.E2E.FirefoxSpec qualified as FirefoxSpec
import Simula.E2E.Game (whatIsMissing)
import Simula.E2E.InputMethodSpec qualified as InputMethodSpec
import Simula.E2E.LauncherSpec qualified as LauncherSpec
import Simula.E2E.WindowSpec qualified as WindowSpec
import Simula.E2E.X11Spec qualified as X11Spec
import Test.Hspec (hspec, runIO)

main :: IO ()
main = hspec $ do
  missing <- runIO whatIsMissing
  ClipboardSpec.spec missing
  WindowSpec.spec missing
  DragAndDropSpec.spec missing
  LauncherSpec.spec missing
  FirefoxSpec.spec missing
  InputMethodSpec.spec missing
  X11Spec.spec missing
