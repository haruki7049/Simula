module Simula.ConfigSpec (spec) where

import Control.Exception (bracket)
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Simula.Config
  ( Configuration
      ( _defaultWindowResolution,
        _defaultWindowScale,
        _followLayers,
        _followView,
        _hiddenEnvironment,
        _holdBehavior,
        _keyBindings,
        _outputScale,
        _passthrough,
        _workingDirectory,
        _xwayland
      ),
    FollowView (_height, _width),
    KeyboardShortcut (KeyboardShortcut, _keyAction),
    Layer (Bottom, Overlay, Top),
    Settings
      ( settingsConfiguration,
        settingsDefaultWindowScale,
        settingsDefaultWindowSize,
        settingsOutputScale,
        settingsWorkingDirectory
      ),
    WindowResolution (WindowResolution),
    configDirectory,
    configFilePath,
    defaultConfiguration,
    followsLayer,
    loadSettingsFrom,
    maxOutputScale,
    maxWindowSide,
    parseConfiguration,
    reloadSettingsFrom,
    renderConfiguration,
    resolveDefaultWindowResolution,
    resolveDefaultWindowScale,
    resolveOutputScale,
    resolveWorkingDirectory,
    withDefaults,
    withoutColors,
  )
import Simula.Keybinding (Action (..), Button (..), Direction (..), HoldBehavior (..), Modifier (..), Scale (..))
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, listDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec
  ( Spec,
    describe,
    expectationFailure,
    it,
    shouldBe,
    shouldNotBe,
    shouldReturn,
    shouldSatisfy,
  )
import Wlroots.LayerShell qualified as Wlr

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

-- | A configuration file with the key bindings only.
sample :: IO Text.Text
sample = Text.readFile "test/data/sample-config.dhall"

-- | The text of a configuration file with one more field, as it is written in
-- Dhall: @_workingDirectory = None Text@.
withField :: String -> Text.Text -> Text.Text
withField field = Text.replace (Text.pack "\n  }\n") (Text.pack ("\n  , " ++ field ++ "\n  }\n"))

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

  describe "resolveOutputScale" $ do
    it "takes a scale which is allowed as it is" $
      map resolveOutputScale [1, 2, 4] `shouldBe` [(1, Nothing), (2, Nothing), (4, Nothing)]
    it "raises 0 to 1, and says so" $
      resolveOutputScale 0 `shouldSatisfy` (\(scale, note) -> scale == 1 && isJust note)
    it "lowers a scale above the largest to it, and says so" $
      resolveOutputScale 5 `shouldSatisfy` (\(scale, note) -> scale == maxOutputScale && isJust note)

  describe "resolveDefaultWindowResolution" $ do
    it "asks for nothing without a resolution" $
      resolveDefaultWindowResolution Nothing `shouldBe` (Nothing, Nothing)
    it "takes a resolution which is allowed as it is" $ do
      resolveDefaultWindowResolution (Just (WindowResolution 900 600)) `shouldBe` (Just (900, 600), Nothing)
      resolveDefaultWindowResolution (Just (WindowResolution 1 1)) `shouldBe` (Just (1, 1), Nothing)
      let largest = fromIntegral maxWindowSide
      resolveDefaultWindowResolution (Just (WindowResolution largest largest)) `shouldBe` (Just (maxWindowSide, maxWindowSide), Nothing)
    it "leaves the size to the client, and says so, when a side is 0" $ do
      resolveDefaultWindowResolution (Just (WindowResolution 0 600)) `shouldSatisfy` (\(size, note) -> isNothing size && isJust note)
      resolveDefaultWindowResolution (Just (WindowResolution 900 0)) `shouldSatisfy` (\(size, note) -> isNothing size && isJust note)
    it "leaves the size to the client, and says so, when a side is above the largest" $
      resolveDefaultWindowResolution (Just (WindowResolution (fromIntegral maxWindowSide + 1) 600)) `shouldSatisfy` (\(size, note) -> isNothing size && isJust note)

  describe "resolveDefaultWindowScale" $ do
    it "takes a number which is more than 0 as it is, with no limit but the engine's" $
      map resolveDefaultWindowScale [1, 0.5, 2.5, 0.01, 40] `shouldBe` [(1, Nothing), (0.5, Nothing), (2.5, Nothing), (0.01, Nothing), (40, Nothing)]
    it "uses 1, and says so, for 0 and for a negative number" $ do
      resolveDefaultWindowScale 0 `shouldSatisfy` (\(scale, note) -> scale == 1 && isJust note)
      resolveDefaultWindowScale (-2) `shouldSatisfy` (\(scale, note) -> scale == 1 && isJust note)
    it "uses 1, and says so, for what is not a number or is too large or too small for the engine" $ do
      resolveDefaultWindowScale (0 / 0) `shouldSatisfy` (\(scale, note) -> scale == 1 && isJust note)
      resolveDefaultWindowScale (1 / 0) `shouldSatisfy` (\(scale, note) -> scale == 1 && isJust note)
      resolveDefaultWindowScale 1.0e300 `shouldSatisfy` (\(scale, note) -> scale == 1 && isJust note)
      resolveDefaultWindowScale 1.0e-300 `shouldSatisfy` (\(scale, note) -> scale == 1 && isJust note)

  describe "parseConfiguration" $ do
    it "reads a configuration file" $ do
      text <- sample
      found <- parseConfiguration "." text
      case found of
        Left reason -> expectationFailure reason
        Right configuration -> do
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
      let withDirectory = withField "_workingDirectory = Some \"/srv/work\"" text
      withDirectory `shouldNotBe` text
      found <- parseConfiguration "." withDirectory
      fmap _workingDirectory found `shouldBe` Right (Just "/srv/work")
    it "takes a file without _hiddenEnvironment to hide none" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _hiddenEnvironment found `shouldBe` Right []
    it "reads _hiddenEnvironment" $ do
      text <- sample
      let named = withField "_hiddenEnvironment = [ \"HYPRLAND_INSTANCE_SIGNATURE\", \"SWAYSOCK\" ]" text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _hiddenEnvironment found `shouldBe` Right ["HYPRLAND_INSTANCE_SIGNATURE", "SWAYSOCK"]
    it "does not take a _hiddenEnvironment which is not a list of names" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_hiddenEnvironment = \"SWAYSOCK\"" text)
      found `shouldSatisfy` either (const True) (const False)
    it "takes a file without the layers which follow the head to have the defaults" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _followLayers found `shouldBe` Right [Bottom, Top, Overlay]
    it "reads the layers which follow the head" $ do
      text <- sample
      let named = withField "_followLayers = [ < Background | Bottom | Top | Overlay >.Top ]" text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _followLayers found `shouldBe` Right [Top]
    it "reads no layers, so that nothing follows the head" $ do
      text <- sample
      let named = withField "_followLayers = [] : List < Background | Bottom | Top | Overlay >" text
      found <- parseConfiguration "." named
      fmap _followLayers found `shouldBe` Right []
    it "does not take a layer which does not exist" $ do
      text <- sample
      let named = withField "_followLayers = [ < Background | Bottom | Top | Overlay >.Middle ]" text
      found <- parseConfiguration "." named
      found `shouldSatisfy` either (const True) (const False)
    it "takes a file without the angle of the view to have the default" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap (_height . _followView) found `shouldBe` Right 15
    it "reads the angle of the view" $ do
      text <- sample
      let named = withField "_followView = { _height = 22.5, _width = 25.0 }" text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap (_height . _followView) found `shouldBe` Right 22.5
    it "takes a file without the angle of the width of the view to have the default" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap (_width . _followView) found `shouldBe` Right 25
    it "reads the angle of the width of the view" $ do
      text <- sample
      let named = withField "_followView = { _height = 15.0, _width = 20.0 }" text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap (_width . _followView) found `shouldBe` Right 20
    it "takes a file without the behavior of the holding keys to have the default" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _holdBehavior found `shouldBe` Right WhileHeld
    it "reads the behavior of the holding keys" $ do
      text <- sample
      let named = withField "_holdBehavior = HoldBehavior.Toggle" text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _holdBehavior found `shouldBe` Right Toggle
    it "takes a file without the passthrough to have it off" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _passthrough found `shouldBe` Right False
    it "reads the passthrough" $ do
      text <- sample
      let named = withField "_passthrough = True" text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _passthrough found `shouldBe` Right True
    it "does not take a passthrough which is not a Bool" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_passthrough = \"yes\"" text)
      found `shouldSatisfy` either (const True) (const False)
    it "takes a file without _xwayland to have it on" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _xwayland found `shouldBe` Right True
    it "reads _xwayland" $ do
      text <- sample
      let named = withField "_xwayland = False" text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _xwayland found `shouldBe` Right False
    it "does not take an _xwayland which is not a Bool" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_xwayland = \"yes\"" text)
      found `shouldSatisfy` either (const True) (const False)
    it "takes a file without the scale of the output to have 1" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _outputScale found `shouldBe` Right 1
    it "reads the scale of the output" $ do
      text <- sample
      let named = withField "_outputScale = 2" text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _outputScale found `shouldBe` Right 2
    it "does not take a scale of the output which is not a whole number" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_outputScale = 1.5" text)
      found `shouldSatisfy` either (const True) (const False)
    it "does not take a negative scale of the output" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_outputScale = -1" text)
      found `shouldSatisfy` either (const True) (const False)
    it "takes a file without the default resolution of a window to have none" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _defaultWindowResolution found `shouldBe` Right Nothing
    it "reads the default resolution of a window" $ do
      text <- sample
      let named = withField "_defaultWindowResolution = Some { _width = 900, _height = 600 }" text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _defaultWindowResolution found `shouldBe` Right (Just (WindowResolution 900 600))
    it "reads None as the default resolution of a window" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_defaultWindowResolution = None { _width : Natural, _height : Natural }" text)
      fmap _defaultWindowResolution found `shouldBe` Right Nothing
    it "does not take a resolution of a window which is not a whole number or is negative" $ do
      text <- sample
      float <- parseConfiguration "." (withField "_defaultWindowResolution = Some { _width = 1.5, _height = 600 }" text)
      float `shouldSatisfy` either (const True) (const False)
      negative <- parseConfiguration "." (withField "_defaultWindowResolution = Some { _width = -1, _height = 600 }" text)
      negative `shouldSatisfy` either (const True) (const False)
    it "does not take a resolution of a window without its height" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_defaultWindowResolution = Some { _width = 900 }" text)
      found `shouldSatisfy` either (const True) (const False)
    it "takes a file without the default scale of a window to have 1" $ do
      text <- sample
      found <- parseConfiguration "." text
      fmap _defaultWindowScale found `shouldBe` Right 1
    it "reads the default scale of a window" $ do
      text <- sample
      let named = withField "_defaultWindowScale = 2.5" text
      named `shouldNotBe` text
      found <- parseConfiguration "." named
      fmap _defaultWindowScale found `shouldBe` Right 2.5
    it "does not take a default scale of a window which is not a number" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_defaultWindowScale = \"2\"" text)
      found `shouldSatisfy` either (const True) (const False)
    it "does not take a behavior which does not exist" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_holdBehavior = HoldBehavior.Sticky" text)
      found `shouldSatisfy` either (const True) (const False)
    it "reads the actions of the pointer, with the unions which the file does not write" $ do
      found <- parse "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_ENTER\", _keyAction = Action.Click Button.Left }, { _keyModifiers = [] : List Modifier, _key = \"KEY_A\", _keyAction = Action.Scroll Direction.Right }, { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_EQUAL\", _keyAction = Action.ScaleWindow Scale.Larger }, { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_M\", _keyAction = Action.MoveWindow }, { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_SPACE\", _keyAction = Action.Hold Button.Middle } ] }"
      fmap (map _keyAction . _keyBindings) found `shouldBe` Right [Click ButtonLeft, Scroll DirectionRight, ScaleWindow Larger, MoveWindow, Hold ButtonMiddle]
    it "does not take a button which does not exist" $ do
      found <- parse "{ _keyBindings = [ { _keyModifiers = [] : List Modifier, _key = \"KEY_A\", _keyAction = Action.Click Button.Back } ] }"
      found `shouldSatisfy` either (const True) (const False)
    it "reads a file which ends with a comment and no line break" $ do
      text <- sample
      found <- parseConfiguration "." (text <> Text.pack "\n-- the end")
      fmap (length . _keyBindings) found `shouldBe` Right 4
    it "does not take a field of the wrong type" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_followView = { _height = \"wide\", _width = 25.0 }" text)
      found `shouldSatisfy` either (const True) (const False)
    it "does not take a file which is not Dhall" $
      parse "this is { not dhall" >>= (`shouldSatisfy` either (const True) (const False))
    it "does not take a file which has left out the key bindings" $ do
      text <- sample
      found <- parseConfiguration "." (Text.replace (Text.pack "_keyBindings") (Text.pack "_keyBinding") text)
      found `shouldSatisfy` either (const True) (const False)
    it "does not take the fields of the original which Simula has no use for" $ do
      text <- sample
      found <- parseConfiguration "." (withField "_backend = \"OpenXR\"" text)
      found `shouldSatisfy` either (const True) (const False)
    it "reads an import which is relative to the directory of the file" $
      withTempDirectory $ \directory -> do
        text <- sample
        Text.writeFile (directory </> "angle.dhall") (Text.pack "22.5")
        found <- parseConfiguration directory (withField "_followView = { _height = ./angle.dhall, _width = 25.0 }" text)
        fmap (_height . _followView) found `shouldBe` Right 22.5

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
    it "shows as a comment the variables which were seen to tell of the compositor under Simula" $
      Text.unpack (renderConfiguration defaultConfiguration)
        `shouldSatisfy` isIn "--   _hiddenEnvironment = [ \"HYPRLAND_INSTANCE_SIGNATURE\", \"HYPRLAND_CMD\", \"SWAYSOCK\", \"I3SOCK\" ]"
    it "hides none in the file which it makes" $ do
      found <- parseConfiguration "." (renderConfiguration defaultConfiguration)
      fmap _hiddenEnvironment found `shouldBe` Right []
    it "has the working directory, which is none" $
      Text.unpack (renderConfiguration defaultConfiguration) `shouldSatisfy` isIn "_workingDirectory = None Text"
    it "reads back a configuration with other values than the defaults" $ do
      text <- sample
      Right written <- parseConfiguration "." text
      found <- parseConfiguration "." (renderConfiguration written)
      found `shouldBe` Right written
    it "names the unions, and leaves their definitions to Simula" $ do
      let text = Text.unpack (renderConfiguration defaultConfiguration)
      text `shouldSatisfy` isIn "Action.TerminateWindow"
      text `shouldSatisfy` isIn "Layer.Bottom"
      text `shouldSatisfy` (not . isIn "let ")

  describe "withDefaults" $ do
    it "defines the unions, so that a file need not" $ do
      found <- parse "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_A\", _keyAction = Action.Shell \"foot\" } ], _followLayers = [ Layer.Top ] }"
      fmap _keyBindings found `shouldBe` Right [KeyboardShortcut [Meta] "KEY_A" (Shell "foot")]
      fmap _followLayers found `shouldBe` Right [Top]
    it "puts the fields which a file may leave out before the file" $
      withDefaults (Text.pack "{ a = 1 }") `shouldSatisfy` Text.isInfixOf (Text.pack "{ _workingDirectory = None Text, _hiddenEnvironment = [] : List Text, _followLayers = ")

  describe "reloadSettingsFrom" $ do
    it "reads the file again, and makes no file when there is none" $
      withHome Nothing $ \home -> do
        let path = configFilePath Nothing home
        reloaded <- reloadSettingsFrom Nothing home
        either (isIn "There is no ") (const False) reloaded `shouldBe` True
        doesFileExist path `shouldReturn` False
    it "takes what the file says now" $
      withHome Nothing $ \home -> do
        _ <- loadSettingsFrom Nothing home
        let path = configFilePath Nothing home
        edited <- Text.readFile path
        Text.writeFile path (Text.replace (Text.pack "_defaultWindowScale = 1.0") (Text.pack "_defaultWindowScale = 2.0") edited)
        reloaded <- reloadSettingsFrom Nothing home
        fmap (settingsDefaultWindowScale . fst) reloaded `shouldBe` Right 2
    it "reports a file which is wrong, and does not fall back to the defaults" $
      withHome Nothing $ \home -> do
        _ <- loadSettingsFrom Nothing home
        Text.writeFile (configFilePath Nothing home) (Text.pack "{ this is not dhall")
        reloaded <- reloadSettingsFrom Nothing home
        either (isIn "Could not read ") (const False) reloaded `shouldBe` True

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
        let named = withField ("_workingDirectory = Some \"" ++ work ++ "\"") text
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") named
        (found, notes) <- loadSettingsFrom Nothing home
        settingsWorkingDirectory found `shouldBe` work
        notes `shouldSatisfy` any (isIn ("begin in " ++ work))
        notes `shouldSatisfy` (not . any (isIn "home directory is used"))
    it "expands ~ in the working directory" $
      withHome Nothing $ \home -> do
        createDirectoryIfMissing True (home </> "work")
        text <- sample
        let named = withField "_workingDirectory = Some \"~/work\"" text
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") named
        (found, _) <- loadSettingsFrom Nothing home
        settingsWorkingDirectory found `shouldBe` home </> "work"
    it "starts in the home directory, and says so, when the directory is not there" $
      withHome Nothing $ \home -> do
        text <- sample
        let named = withField "_workingDirectory = Some \"/nonexistent-simula-directory\"" text
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") named
        (found, notes) <- loadSettingsFrom Nothing home
        settingsWorkingDirectory found `shouldBe` home
        notes `shouldSatisfy` any (\note -> "does not exist" `isIn` note)
    it "starts in the home directory, and says so, when the path is not absolute" $
      withHome Nothing $ \home -> do
        text <- sample
        let named = withField "_workingDirectory = Some \"work\"" text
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
    it "uses the scale of the file for the output" $
      withHome Nothing $ \home -> do
        text <- sample
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") (withField "_outputScale = 2" text)
        (found, notes) <- loadSettingsFrom Nothing home
        settingsOutputScale found `shouldBe` 2
        notes `shouldSatisfy` (not . any (isIn "the scale"))
    it "holds a scale which is not allowed to the nearest, and says so" $
      withHome Nothing $ \home -> do
        text <- sample
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") (withField "_outputScale = 9" text)
        (found, notes) <- loadSettingsFrom Nothing home
        settingsOutputScale found `shouldBe` maxOutputScale
        notes `shouldSatisfy` any (isIn "the scale 4 is used")
    it "starts the windows at the size of the file" $
      withHome Nothing $ \home -> do
        text <- sample
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") (withField "_defaultWindowResolution = Some { _width = 900, _height = 600 }" text)
        (found, notes) <- loadSettingsFrom Nothing home
        settingsDefaultWindowSize found `shouldBe` Just (900, 600)
        notes `shouldSatisfy` any (isIn "The windows start at 900 by 600")
    it "leaves the size to the clients, and says so, when the resolution is not allowed" $
      withHome Nothing $ \home -> do
        text <- sample
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") (withField "_defaultWindowResolution = Some { _width = 0, _height = 600 }" text)
        (found, notes) <- loadSettingsFrom Nothing home
        settingsDefaultWindowSize found `shouldBe` Nothing
        notes `shouldSatisfy` any (isIn "the clients choose the size of their windows")
    it "has no default resolution of a window without it, and the file which Simula makes has none" $
      withHome Nothing $ \home -> do
        (found, _) <- loadSettingsFrom Nothing home
        settingsDefaultWindowSize found `shouldBe` Nothing
        _defaultWindowResolution defaultConfiguration `shouldBe` Nothing
    it "starts the windows at the scale of the file" $
      withHome Nothing $ \home -> do
        text <- sample
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") (withField "_defaultWindowScale = 2.5" text)
        (found, notes) <- loadSettingsFrom Nothing home
        settingsDefaultWindowScale found `shouldBe` 2.5
        notes `shouldSatisfy` any (isIn "The windows start at a scale of 2.5")
    it "starts the windows at a scale of 1, and says so, when the scale is not allowed" $
      withHome Nothing $ \home -> do
        text <- sample
        Text.writeFile (home </> ".config" </> "Simula" </> "config.dhall") (withField "_defaultWindowScale = -1.0" text)
        (found, notes) <- loadSettingsFrom Nothing home
        settingsDefaultWindowScale found `shouldBe` 1
        notes `shouldSatisfy` any (isIn "the scale 1.0 is used")
        notes `shouldSatisfy` (not . any (isIn "The windows start at a scale"))
    it "has a scale of 1 in the defaults" $ do
      _outputScale defaultConfiguration `shouldBe` 1
    it "has no working directory in the defaults" $
      _workingDirectory defaultConfiguration `shouldBe` Nothing
    it "hides no variable of the environment in the defaults" $
      _hiddenEnvironment defaultConfiguration `shouldBe` []
  where
    isIn needle haystack = Text.pack needle `Text.isInfixOf` Text.pack haystack
