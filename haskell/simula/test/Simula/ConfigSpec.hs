module Simula.ConfigSpec (spec) where

import Control.Exception (bracket)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Simula.Config
import Simula.Keybinding (Action (..), Modifier (..))
import Wlroots.LayerShell qualified as Wlr
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, listDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec

-- | A directory which is made for the test and removed after it.
withTempDirectory :: (FilePath -> IO a) -> IO a
withTempDirectory action = do
  temporary <- getTemporaryDirectory
  number <- atomicModifyIORef' counter (\n -> (n + 1, n))
  let directory = temporary </> ("simula-config-test-" ++ show number)
  bracket (createDirectoryIfMissing True directory >> pure directory) removeDirectoryRecursive action

{-# NOINLINE counter #-}
counter :: IORef Int
counter = unsafePerformIO (newIORef 0)

-- | A home directory with a configuration file with the text in the place where
-- Simula looks for it, if there is a text.
withHome :: Maybe String -> (FilePath -> IO a) -> IO a
withHome contents action = withTempDirectory $ \home -> do
  let directory = home </> ".config" </> "Simula"
  createDirectoryIfMissing True directory
  mapM_ (writeFile (directory </> "config.dhall")) contents
  action home

parse :: String -> IO (Either String Configuration)
parse = parseConfiguration "." . Text.pack

-- | A configuration file with every field.
sample :: IO Text.Text
sample = Text.readFile "test/data/sample-config.dhall"

spec :: Spec
spec = do
  describe "configDirectory" $ do
    it "is Simula in XDG_CONFIG_HOME" $
      configDirectory (Just "/xdg") "/home/me" `shouldBe` "/xdg/Simula"
    it "is Simula in .config of the home directory without XDG_CONFIG_HOME" $
      configDirectory Nothing "/home/me" `shouldBe` "/home/me/.config/Simula"
    it "ignores an XDG_CONFIG_HOME which is empty or not an absolute path" $ do
      configDirectory (Just "") "/home/me" `shouldBe` "/home/me/.config/Simula"
      configDirectory (Just "relative/dir") "/home/me" `shouldBe` "/home/me/.config/Simula"

  describe "resolveWorkingDirectory" $ do
    it "is the home directory when nothing is named" $
      resolveWorkingDirectory "/home/me" Nothing `shouldBe` ("/home/me", Nothing)
    it "takes an absolute path as it is" $
      resolveWorkingDirectory "/home/me" (Just "/srv/work") `shouldBe` ("/srv/work", Nothing)
    it "takes ~ for the home directory" $ do
      resolveWorkingDirectory "/home/me" (Just "~") `shouldBe` ("/home/me", Nothing)
      resolveWorkingDirectory "/home/me" (Just "~/work/code") `shouldBe` ("/home/me/work/code", Nothing)
    it "does not take the home directory of another user" $ do
      let (directory, problem) = resolveWorkingDirectory "/home/me" (Just "~you/work")
      directory `shouldBe` "/home/me"
      problem `shouldSatisfy` (/= Nothing)
    it "does not take a path which is not absolute" $ do
      let (directory, problem) = resolveWorkingDirectory "/home/me" (Just "work")
      directory `shouldBe` "/home/me"
      problem `shouldSatisfy` (/= Nothing)
    it "does not take an empty path" $ do
      let (directory, problem) = resolveWorkingDirectory "/home/me" (Just "")
      directory `shouldBe` "/home/me"
      problem `shouldSatisfy` (/= Nothing)

  describe "parseConfiguration" $ do
    it "reads a configuration file" $ do
      text <- sample
      found <- parseConfiguration "." text
      case found of
        Left reason -> expectationFailure reason
        Right configuration -> do
          _backend configuration `shouldBe` "OpenXR"
          _startingApps configuration `shouldBe` StartingApps (Just "launchTerminal") Nothing Nothing Nothing Nothing
          _defaultWindowResolution configuration `shouldBe` Just (900, 900)
          _defaultWindowScale configuration `shouldBe` 1.0
          _scenes configuration `shouldBe` []
          _keyBindings configuration `shouldSatisfy` elem (KeyboardShortcut [Meta] "KEY_SLASH" (Shell "foot"))
          _keyBindings configuration `shouldSatisfy` elem (KeyboardShortcut [Meta] "KEY_K" (Shell "firefox -new-window"))
          length (_keyBindings configuration) `shouldBe` 4
    it "does not take an action which does not exist" $ do
      text <- sample
      found <- parseConfiguration "." (Text.replace (Text.pack "Action.TerminateWindow") (Text.pack "Action.TerminateWindo") text)
      found `shouldSatisfy` either (const True) (const False)
    it "does not take a modifier which does not exist" $ do
      text <- sample
      found <- parseConfiguration "." (Text.replace (Text.pack "Modifier.Shift") (Text.pack "Modifier.Super") text)
      found `shouldSatisfy` either (const True) (const False)
    it "does not take the old form of a binding, which is made of text" $ do
      text <- sample
      let old = Text.replace (Text.pack "{ _keyModifiers = [ Modifier.Meta ], _key = \"KEY_SLASH\", _keyAction = Action.Shell \"foot\" }") (Text.pack "{ _keyCombination = [\"KEY_MASK_META\", \"KEY_SLASH\"], _keyAction = \"launchTerminal\" }") text
      old `shouldNotBe` text
      found <- parseConfiguration "." old
      found `shouldSatisfy` either (const True) (const False)
    it "takes a file without the working directory to have none" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _workingDirectory found `shouldBe` Right Nothing
    it "reads the working directory" $ do
      text <- sample
      let withDirectory = Text.replace (Text.pack ", _scenes = [] : List Text") (Text.pack ", _scenes = [] : List Text\n  , _workingDirectory = Some \"/srv/work\"") text
      withDirectory `shouldNotBe` text
      found <- parseConfiguration "." withDirectory
      fmap _workingDirectory found `shouldBe` Right (Just "/srv/work")
    it "takes a file without the layers which follow the head to have the defaults" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _followLayers found `shouldBe` Right [Bottom, Top, Overlay]
    it "reads the layers which follow the head" $ do
      text <- sample
      let named = Text.replace (Text.pack ", _scenes = [] : List Text") (Text.pack ", _scenes = [] : List Text\n  , _followLayers = [ < Background | Bottom | Top | Overlay >.Top ]") text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _followLayers found `shouldBe` Right [Top]
    it "reads no layers, so that nothing follows the head" $ do
      text <- sample
      let named = Text.replace (Text.pack ", _scenes = [] : List Text") (Text.pack ", _scenes = [] : List Text\n  , _followLayers = [] : List < Background | Bottom | Top | Overlay >") text
      found <- parseConfiguration "." named
      fmap _followLayers found `shouldBe` Right []
    it "does not take a layer which does not exist" $ do
      text <- sample
      let named = Text.replace (Text.pack ", _scenes = [] : List Text") (Text.pack ", _scenes = [] : List Text\n  , _followLayers = [ < Background | Bottom | Top | Overlay >.Middle ]") text
      found <- parseConfiguration "." named
      found `shouldSatisfy` either (const True) (const False)
    it "takes a file without the angle of the view to have the default" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _followViewAngle found `shouldBe` Right 15
    it "reads the angle of the view" $ do
      text <- sample
      let named = Text.replace (Text.pack ", _scenes = [] : List Text") (Text.pack ", _scenes = [] : List Text\n  , _followViewAngle = 22.5") text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _followViewAngle found `shouldBe` Right 22.5
    it "takes a file without the angle of the width of the view to have the default" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _followViewWidthAngle found `shouldBe` Right 25
    it "reads the angle of the width of the view" $ do
      text <- sample
      let named = Text.replace (Text.pack ", _scenes = [] : List Text") (Text.pack ", _scenes = [] : List Text\n  , _followViewWidthAngle = 20.0") text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _followViewWidthAngle found `shouldBe` Right 20
    it "reads a file which ends with a comment and no line break" $ do
      text <- sample
      found <- parseConfiguration "." (text <> Text.pack "\n-- the end")
      fmap _backend found `shouldBe` Right "OpenXR"
    it "does not take a field of the wrong type" $ do
      text <- sample
      found <- parseConfiguration "." (Text.replace (Text.pack "_backend = \"OpenXR\"") (Text.pack "_backend = 5") text)
      found `shouldSatisfy` either (const True) (const False)
    it "does not take a file which is not Dhall" $
      parse "this is { not dhall" >>= (`shouldSatisfy` either (const True) (const False))
    it "does not take a file which has left out a field" $ do
      text <- sample
      found <- parseConfiguration "." (Text.replace (Text.pack ", _scenes = [] : List Text") Text.empty text)
      found `shouldSatisfy` either (const True) (const False)
    it "reads an import which is relative to the directory of the file" $
      withTempDirectory $ \directory -> do
        text <- sample
        Text.writeFile (directory </> "backend.dhall") (Text.pack "\"OpenXR\"")
        let imported = Text.replace (Text.pack "_backend = \"OpenXR\"") (Text.pack "_backend = ./backend.dhall") text
        found <- parseConfiguration directory imported
        fmap _backend found `shouldBe` Right "OpenXR"

  describe "followsLayer" $ do
    it "follows the layers which are named" $
      map (followsLayer [Bottom, Top]) [Wlr.Background, Wlr.Bottom, Wlr.Top, Wlr.Overlay] `shouldBe` [False, True, True, False]
    it "follows nothing when no layer is named" $
      map (followsLayer []) [Wlr.Background, Wlr.Bottom, Wlr.Top, Wlr.Overlay] `shouldBe` replicate 4 False

  describe "withoutColors" $ do
    it "takes out the codes of colors" $
      withoutColors "\ESC[1;31mError\ESC[0m: Invalid input" `shouldBe` "Error: Invalid input"
    it "leaves a text without codes as it is" $
      withoutColors "plain [text]" `shouldBe` "plain [text]"
    it "leaves out a code which is cut off" $
      withoutColors "end\ESC[" `shouldBe` "end"
    it "does not leave the codes in what a file which is not Dhall says" $ do
      found <- parse "this is { not dhall"
      either (elem '\ESC') (const False) found `shouldBe` False

  describe "renderConfiguration" $ do
    it "is Dhall which reads back as the same configuration" $ do
      found <- parseConfiguration "." (renderConfiguration defaultConfiguration)
      found `shouldBe` Right defaultConfiguration
    it "says in a comment what the file is" $
      Text.unpack (renderConfiguration defaultConfiguration) `shouldSatisfy` isIn "-- The configuration of Simula"
    it "has the working directory, which is none" $
      Text.unpack (renderConfiguration defaultConfiguration) `shouldSatisfy` isIn "_workingDirectory = None Text"
    it "reads back a configuration with other values than the defaults" $ do
      text <- sample
      Right written <- parseConfiguration "." text
      found <- parseConfiguration "." (renderConfiguration written)
      found `shouldBe` Right written
    it "names the unions once, at the top" $ do
      let text = Text.unpack (renderConfiguration defaultConfiguration)
      text `shouldSatisfy` isIn "let Action = < TerminateWindow | Shell : Text >"
      text `shouldSatisfy` isIn "Action.TerminateWindow"
      text `shouldSatisfy` isIn "let Layer = < Background | Bottom | Top | Overlay >"
      text `shouldSatisfy` isIn "Layer.Bottom"

  describe "withDefaults" $
    it "puts the fields which a file may leave out before the file" $
      withDefaults (Text.pack "{ a = 1 }") `shouldSatisfy` Text.isPrefixOf (Text.pack "{ _workingDirectory = None Text, _followLayers = ")

  describe "loadSettingsFrom" $ do
    it "makes the file with the defaults when there is none, and uses it" $
      withHome Nothing $ \home -> do
        let path = home </> ".config" </> "Simula" </> "config.dhall"
        doesFileExist path `shouldReturn` False
        (found, notes) <- loadSettingsFrom Nothing home
        doesFileExist path `shouldReturn` True
        settingsConfiguration found `shouldBe` defaultConfiguration
        settingsWorkingDirectory found `shouldBe` home
        notes `shouldSatisfy` any (isIn "Made ")
        notes `shouldSatisfy` any (isIn "Read ")
    it "makes the directory too, where XDG_CONFIG_HOME points to one which is not there" $
      withTempDirectory $ \root -> do
        let path = root </> "not" </> "yet" </> "Simula" </> "config.dhall"
        _ <- loadSettingsFrom (Just (root </> "not" </> "yet")) "/nonexistent-home"
        doesFileExist path `shouldReturn` True
    it "makes the file once, and leaves it alone after" $
      withHome Nothing $ \home -> do
        let path = home </> ".config" </> "Simula" </> "config.dhall"
        _ <- loadSettingsFrom Nothing home
        -- The user changes it
        edited <- Text.readFile path
        Text.writeFile path (edited <> Text.pack "\n-- mine\n")
        (_, notes) <- loadSettingsFrom Nothing home
        notes `shouldSatisfy` (not . any (isIn "Made "))
        kept <- Text.readFile path
        kept `shouldBe` (edited <> Text.pack "\n-- mine\n")
    it "leaves no temporary file behind" $
      withHome Nothing $ \home -> do
        _ <- loadSettingsFrom Nothing home
        listDirectory (home </> ".config" </> "Simula") `shouldReturn` ["config.dhall"]
    it "uses the defaults, and says so, when the file cannot be made" $
      withTempDirectory $ \home -> do
        -- A file where the directory of the configuration has to be
        writeFile (home </> ".config") ""
        (found, notes) <- loadSettingsFrom Nothing home
        settingsConfiguration found `shouldBe` defaultConfiguration
        settingsWorkingDirectory found `shouldBe` home
        notes `shouldSatisfy` any (isIn "could not be made")
    it "looks in XDG_CONFIG_HOME first" $
      withTempDirectory $ \root -> do
        text <- sample
        let directory = root </> "Simula"
        createDirectoryIfMissing True directory
        Text.writeFile (directory </> "config.dhall") text
        (_, notes) <- loadSettingsFrom (Just root) "/nonexistent-home"
        notes `shouldSatisfy` any (\note -> "Read " `isIn` note)
    it "reads the file, and starts in the directory it names" $
      withTempDirectory $ \work -> withHome Nothing $ \home -> do
        text <- sample
        let named = Text.replace (Text.pack ", _scenes = [] : List Text") (Text.pack (", _scenes = [] : List Text\n  , _workingDirectory = Some \"" ++ work ++ "\"")) text
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") named
        (found, notes) <- loadSettingsFrom Nothing home
        settingsWorkingDirectory found `shouldBe` work
        notes `shouldSatisfy` any (isIn ("begin in " ++ work))
        notes `shouldSatisfy` (not . any (isIn "home directory is used"))
    it "expands ~ in the working directory" $
      withHome Nothing $ \home -> do
        createDirectoryIfMissing True (home </> "work")
        text <- sample
        let named = Text.replace (Text.pack ", _scenes = [] : List Text") (Text.pack ", _scenes = [] : List Text\n  , _workingDirectory = Some \"~/work\"") text
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") named
        (found, _) <- loadSettingsFrom Nothing home
        settingsWorkingDirectory found `shouldBe` home </> "work"
    it "starts in the home directory, and says so, when the directory is not there" $
      withHome Nothing $ \home -> do
        text <- sample
        let named = Text.replace (Text.pack ", _scenes = [] : List Text") (Text.pack ", _scenes = [] : List Text\n  , _workingDirectory = Some \"/nonexistent-simula-directory\"") text
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") named
        (found, notes) <- loadSettingsFrom Nothing home
        settingsWorkingDirectory found `shouldBe` home
        notes `shouldSatisfy` any (\note -> "does not exist" `isIn` note)
    it "starts in the home directory, and says so, when the path is not absolute" $
      withHome Nothing $ \home -> do
        text <- sample
        let named = Text.replace (Text.pack ", _scenes = [] : List Text") (Text.pack ", _scenes = [] : List Text\n  , _workingDirectory = Some \"work\"") text
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") named
        (found, notes) <- loadSettingsFrom Nothing home
        settingsWorkingDirectory found `shouldBe` home
        notes `shouldSatisfy` any (\note -> "not an absolute path" `isIn` note)
    it "uses the defaults, and says so, when the file cannot be read" $
      withHome (Just "this is { not dhall") $ \home -> do
        (found, notes) <- loadSettingsFrom Nothing home
        settingsConfiguration found `shouldBe` defaultConfiguration
        settingsWorkingDirectory found `shouldBe` home
        notes `shouldSatisfy` any (\note -> "the defaults are used" `isIn` note)
    it "has no working directory in the defaults" $
      _workingDirectory defaultConfiguration `shouldBe` Nothing
  where
    isIn needle haystack = Text.pack needle `Text.isInfixOf` Text.pack haystack
