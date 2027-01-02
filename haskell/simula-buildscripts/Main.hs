-- | The tasks of the Justfile, one subcommand each: `cabal run simula-buildscripts -- build`.
-- They run in the root of the repository, which is the directory they are started in.
module Main (main) where

import Control.Monad (forM_)
import Data.List (isSuffixOf)
import Scripts.Common (replaceWith, run)
import Scripts.Smoke qualified as Smoke
import Scripts.SmokeGpu qualified as SmokeGpu
import Scripts.TestKeys qualified as TestKeys
import System.Directory (copyFile, createDirectoryIfMissing, listDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeFileName, (</>))
import System.IO (BufferMode (..), hPutStr, hPutStrLn, hSetBuffering, stderr, stdout)
import System.Process (readProcessWithExitCode)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  arguments <- getArgs
  case arguments of
    ["build"] -> build >>= exitWith
    ["run"] -> replaceWith "godot" ["--path", "./godot"]
    ["editor"] -> replaceWith "godot" ["--path", "./godot", "--editor"]
    ["import"] -> importProject >>= exitWith
    ["test"] -> run "cabal" ["test", "all"] >>= exitWith
    ["bench"] -> run "cabal" ["bench", "simula", "--enable-benchmarks"] >>= exitWith
    ["clean"] -> clean
    ["watch"] -> replaceWith "ghcid" ["--command=" ++ unwords (["cabal", "repl", "--enable-multi-repl", "--repl-options=-fobject-code"] ++ watched)]
    ["smoke"] -> Smoke.main >>= exitWith
    ["smoke-gpu"] -> SmokeGpu.main >>= exitWith
    ["test-keys"] -> TestKeys.main >>= exitWith
    _ -> do
      hPutStrLn stderr ("usage: simula-buildscripts " ++ unwords (map fst tasks))
      mapM_ (\(name, what) -> hPutStrLn stderr ("  " ++ name ++ ": " ++ what)) tasks
      exitWith (ExitFailure 2)

-- | The subcommands, and what each does.
tasks :: [(String, String)]
tasks =
  [ ("build", "builds the plugin and installs it into godot/bin/linux"),
    ("run", "runs the game"),
    ("editor", "opens the Godot editor"),
    ("import", "imports the Godot project; required once after a fresh checkout"),
    ("test", "runs the tests: the pure functions, and the end-to-end tests (simula-e2e)"),
    ("bench", "runs the benchmark of the compositor"),
    ("clean", "removes the installed plugin libraries"),
    ("watch", "watches the plugin and the library with ghcid"),
    ("smoke", "builds the scene without a headset or a window, and checks it"),
    ("smoke-gpu", "shows the windows of real Wayland clients with a real GPU, and checks that they are drawn"),
    ("test-keys", "checks that the keys of a keyboard reach the game on the headless display server")
  ]

-- | What `watch` loads: the plugin and the libraries of the repository. It is not `all`, as GHC
-- panics ("GHC not built to link this way: LinkInMemory") when a library without modules, which
-- hswlroots-tests has, is loaded together with other units.
watched :: [String]
watched = ["hslibinput:lib:hslibinput", "hswlroots:lib:hswlroots", "simula:lib:simula", "simula:flib:simula-plugin"]

-- | Builds the plugin and installs it into godot/bin/linux.
build :: IO ExitCode
build = do
  built <- run "cabal" ["build", "all"]
  case built of
    ExitFailure _ -> pure built
    ExitSuccess -> do
      -- Where cabal has put the library which it built
      (listed, out, err) <- readProcessWithExitCode "cabal" ["list-bin", "flib:simula-plugin"] ""
      case listed of
        ExitFailure _ -> hPutStr stderr err >> pure listed
        ExitSuccess -> do
          let library = strip out
          copyFile library ("./godot/bin/linux" </> takeFileName library)
          pure ExitSuccess
  where
    strip = reverse . dropWhile (`elem` " \t\r\n") . reverse . dropWhile (`elem` " \t\r\n")

-- | Imports the Godot project. Without the extension list, Godot crashes on the first import of
-- a project whose extension registers a class (godotengine/godot#111645).
importProject :: IO ExitCode
importProject = do
  createDirectoryIfMissing True ("godot" </> ".godot")
  writeFile ("godot" </> ".godot" </> "extension_list.cfg") "res://simula.gdextension\n"
  run "godot" ["--headless", "--xr-mode", "off", "--path", "./godot", "--import"]

-- | Removes the installed plugin libraries.
clean :: IO ()
clean = do
  let directory = "godot" </> "bin" </> "linux"
  names <- listDirectory directory
  forM_ [name | name <- names, ".so" `isSuffixOf` name] $ \name -> removeFile (directory </> name)
