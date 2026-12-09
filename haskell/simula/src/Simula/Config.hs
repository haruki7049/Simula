-- | The configuration file @config.dhall@, which lives in @$XDG_CONFIG_HOME/Simula@,
-- or @~/.config/Simula@ if that is not set.
--
-- The schema is that of the original Simula (@SimulaVR/Simula@): one record, with
-- the same fields, of the same types, in the same places. A configuration file of the
-- original is read as it is. There is one more field, @_workingDirectory@, which
-- says where the programs which Simula starts begin. The file may leave it out; it
-- is then taken to be @None Text@.
--
-- Every field of the schema is read and checked, but only @_workingDirectory@ and
-- @_keyBindings@ have an effect for now (and of the bindings, only those for the
-- actions which are made): the rest is for features which are not made yet.
module Simula.Config
  ( -- * The schema
    Configuration (..),
    StartingApps (..),
    KeyboardShortcut (..),
    KeyboardRemapping (..),
    defaultConfiguration,

    -- * Where it is
    configDirectory,
    configFileName,

    -- * Making it
    renderConfiguration,
    generateConfiguration,

    -- * Reading it
    withDefaults,
    withoutColors,
    parseConfiguration,
    Loaded (..),
    loadConfiguration,

    -- * The working directory
    resolveWorkingDirectory,

    -- * Everything at the start
    Settings (..),
    loadSettings,
    loadSettingsFrom,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException, SomeException, displayException, onException, try)
import Data.Char (isAlpha)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Dhall (FromDhall, InputSettings, ToDhall, auto, defaultInputSettings, embed, inject, inputWithSettings, rootDirectory)
import Dhall.Core qualified
import GHC.Generics (Generic)
import Lens.Family (set)
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getHomeDirectory, removeFile, renameFile)
import System.Environment (lookupEnv)
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.IO (hClose, hSetEncoding, openTempFile, utf8)

-- The schema ------------------------------------------------------------------

-- | Where the starting apps go. Each is a shell command, or a special command.
data StartingApps = StartingApps
  { _center :: Maybe String,
    _right :: Maybe String,
    _bottom :: Maybe String,
    _left :: Maybe String,
    _top :: Maybe String
  }
  deriving (Eq, Generic, Show)

data KeyboardShortcut = KeyboardShortcut
  { _keyCombination :: [String],
    _keyAction :: String
  }
  deriving (Eq, Generic, Show)

data KeyboardRemapping = KeyboardRemapping
  { _keyOriginal :: String,
    _keyMappedTo :: String
  }
  deriving (Eq, Generic, Show)

-- | The fields are those of the original, in its order, and then one more.
data Configuration = Configuration
  { _backend :: String,
    _startingApps :: StartingApps,
    _defaultWindowResolution :: Maybe (Natural, Natural),
    _defaultWindowScale :: Double,
    _mouseSensitivityScaler :: Double,
    _keyBindings :: [KeyboardShortcut],
    _keyRemappings :: [KeyboardRemapping],
    _environmentDefault :: String,
    _scenes :: [String],
    -- | Where the programs which Simula starts begin. Not in the original.
    _workingDirectory :: Maybe String
  }
  deriving (Eq, Generic, Show)

instance FromDhall StartingApps

instance FromDhall KeyboardShortcut

instance FromDhall KeyboardRemapping

instance FromDhall Configuration

instance ToDhall StartingApps

instance ToDhall KeyboardShortcut

instance ToDhall KeyboardRemapping

instance ToDhall Configuration

-- | What Simula uses without a configuration file: the defaults of the original,
-- except for the backend, as only OpenXR is left, and for @toggleGrabMode@, which
-- is left out as the key which captures the mouse is fixed (see "Simula.Keybinding").
defaultConfiguration :: Configuration
defaultConfiguration =
  Configuration
    { _backend = "OpenXR",
      _startingApps = StartingApps Nothing Nothing Nothing Nothing Nothing,
      _defaultWindowResolution = Just (900, 900),
      _defaultWindowScale = 1.0,
      _mouseSensitivityScaler = 1.0,
      _keyBindings =
        [ KeyboardShortcut ["KEY_MASK_META", "KEY_BACKSPACE"] "terminateWindow",
          KeyboardShortcut ["KEY_MASK_META", "KEY_SLASH"] "launchTerminal",
          KeyboardShortcut ["KEY_MASK_META", "KEY_APOSTROPHE"] "moveCursor",
          KeyboardShortcut ["KEY_MASK_META", "KEY_ENTER"] "clickLeft",
          KeyboardShortcut ["KEY_MASK_META", "KEY_MASK_SHIFT", "KEY_ENTER"] "clickRight",
          KeyboardShortcut ["KEY_MASK_META", "KEY_ALT_R"] "grabWindow",
          KeyboardShortcut ["KEY_MASK_META", "KEY_ALT_L"] "grabWindow",
          KeyboardShortcut ["KEY_MASK_META", "KEY_A"] "launchAppLauncher",
          KeyboardShortcut ["KEY_MASK_META", "KEY_E"] "cycleEnvironment",
          KeyboardShortcut ["KEY_MASK_META", "KEY_F"] "orientWindowTowardsGaze",
          KeyboardShortcut ["KEY_MASK_META", "KEY_9"] "scaleWindowDown",
          KeyboardShortcut ["KEY_MASK_META", "KEY_0"] "scaleWindowUp",
          KeyboardShortcut ["KEY_MASK_META", "KEY_MINUS"] "zoomOut",
          KeyboardShortcut ["KEY_MASK_META", "KEY_EQUAL"] "zoomIn",
          KeyboardShortcut ["KEY_MASK_META", "KEY_LEFT"] "contractWindowHorizontally",
          KeyboardShortcut ["KEY_MASK_META", "KEY_RIGHT"] "extendWindowHorizontally",
          KeyboardShortcut ["KEY_MASK_META", "KEY_UP"] "contractWindowVertically",
          KeyboardShortcut ["KEY_MASK_META", "KEY_DOWN"] "extendWindowVertically",
          KeyboardShortcut ["KEY_MASK_META", "KEY_S"] "resizeWindowToDefaultSize",
          KeyboardShortcut ["KEY_MASK_META", "KEY_COMMA"] "pullWindow",
          KeyboardShortcut ["KEY_MASK_META", "KEY_PERIOD"] "pushWindow",
          KeyboardShortcut ["KEY_MASK_META", "KEY_W"] "launchHMDWebCam",
          KeyboardShortcut ["KEY_MASK_META", "KEY_R"] "emacsclient -c",
          KeyboardShortcut ["KEY_MASK_META", "KEY_MASK_SHIFT", "KEY_ESCAPE"] "terminateSimula",
          KeyboardShortcut ["KEY_MASK_META", "KEY_MASK_ALT", "KEY_UP"] "increaseTransparency",
          KeyboardShortcut ["KEY_MASK_META", "KEY_MASK_ALT", "KEY_DOWN"] "decreaseTransparency",
          KeyboardShortcut ["KEY_PRINT"] "toggleScreenshotMode",
          KeyboardShortcut ["KEY_MASK_SHIFT", "KEY_PRINT"] "takeScreenshotGlobal",
          KeyboardShortcut ["KEY_MASK_META", "KEY_K"] "firefox -new-window",
          KeyboardShortcut ["KEY_MASK_META", "KEY_G"] "google-chrome-stable --new-window news.ycombinator.com",
          KeyboardShortcut ["KEY_MASK_META", "KEY_J"] "gvim"
        ],
      _keyRemappings = [],
      _environmentDefault = "AllSkyFree_Sky_EpicBlueSunset_Equirect.png",
      _scenes = [],
      _workingDirectory = Nothing
    }

-- Where it is -----------------------------------------------------------------

-- | The name of the configuration file
configFileName :: FilePath
configFileName = "config.dhall"

-- | The directory of the configuration, given @XDG_CONFIG_HOME@, if it is set, and
-- the home directory. A value which is not an absolute path is ignored, as the
-- XDG specification says.
configDirectory :: Maybe FilePath -> FilePath -> FilePath
configDirectory xdgConfigHome home = base </> "Simula"
  where
    base = case xdgConfigHome of
      Just directory | isAbsolute directory -> directory
      _ -> home </> ".config"

-- Making it -------------------------------------------------------------------

-- | The text of a configuration file: the configuration, with a comment which says
-- what the file is. The text is Dhall, which reads back as the same configuration.
renderConfiguration :: Configuration -> Text
renderConfiguration configuration =
  Text.unlines (map Text.pack header) <> Text.pack "\n" <> Dhall.Core.pretty (embed inject configuration) <> Text.pack "\n"
  where
    header =
      [ "-- The configuration of Simula. Simula made this file with the defaults, as there was none.",
        "-- Change it as you like: Simula does not write it again.",
        "--",
        "-- The schema is that of the original Simula (https://github.com/SimulaVR/Simula): the same",
        "-- fields, of the same types, in the same places. Every field is read and checked, but only",
        "-- _workingDirectory and _keyBindings have an effect so far.",
        "--",
        "-- _workingDirectory is where the programs which Simula starts begin. It is not in the",
        "-- original. `None Text` is the home directory; `Some \"~/work\"` is a directory in it. A path",
        "-- is absolute, or starts with ~ for the home directory."
      ]

-- | Makes the configuration file in the directory, with the defaults, and the directory
-- if it is not there. The file is written whole under another name and then put in
-- its place, so that a file which is half written is never taken for the real one.
-- Left is what went wrong.
generateConfiguration :: FilePath -> IO (Either String ())
generateConfiguration directory = do
  result <- try $ do
    createDirectoryIfMissing True directory
    (temporary, handle) <- openTempFile directory (configFileName ++ ".tmp")
    let write = do
          hSetEncoding handle utf8
          Text.hPutStr handle (renderConfiguration defaultConfiguration)
          hClose handle
          renameFile temporary (directory </> configFileName)
    write `onException` (hClose handle >> removeFile temporary)
  pure (either (Left . displayException . (\e -> e :: IOException)) Right result)

-- Reading it ------------------------------------------------------------------

-- | The text of a configuration file with the fields which the file may leave out.
-- The fields of the file take the place of these, so a file of the original, which
-- has no @_workingDirectory@, is taken to have @None Text@.
withDefaults :: Text -> Text
withDefaults contents =
  Text.concat
    [ Text.pack "{ _workingDirectory = None Text }\n  // (",
      contents,
      -- A comment at the end of the file would take the bracket along with it
      Text.pack "\n  )\n"
    ]

-- | The text without the codes which color it in a terminal. Dhall puts them into
-- its messages, which are read in a log, not on a terminal.
withoutColors :: String -> String
withoutColors [] = []
withoutColors ('\ESC' : '[' : rest) = withoutColors (drop 1 (dropWhile (not . isAlpha) rest))
withoutColors (c : rest) = c : withoutColors rest

-- | Reads the text of a configuration file, with the directory which its imports
-- are relative to. Left is what went wrong, in the words of Dhall.
parseConfiguration :: FilePath -> Text -> IO (Either String Configuration)
parseConfiguration directory contents = do
  result <- try (inputWithSettings settings auto (withDefaults contents))
  pure (either (Left . withoutColors . displayException . (\e -> e :: SomeException)) Right result)
  where
    settings :: InputSettings
    settings = set rootDirectory directory defaultInputSettings

-- | What became of the search for the configuration file.
data Loaded
  = -- | There is no file at the path
    NoFile FilePath
  | -- | The file at the path was read
    Loaded FilePath Configuration
  | -- | The file at the path could not be read, for the reason
    Failed FilePath String

-- | Reads the configuration file in the directory, if there is one.
loadConfiguration :: FilePath -> IO Loaded
loadConfiguration directory = do
  let path = directory </> configFileName
  exists <- doesFileExist path
  if not exists
    then pure (NoFile path)
    else do
      contents <- try (Text.readFile path)
      case contents of
        Left e -> pure (Failed path (displayException (e :: SomeException)))
        Right text -> either (Failed path) (Loaded path) <$> parseConfiguration (takeDirectory path) text

-- The working directory -------------------------------------------------------

-- | The directory which the configuration names, given the home directory: the
-- home directory itself when none is named. A path starts with @~@ for the home
-- directory, or is absolute. The second part is what is wrong with the path, if
-- anything is, in which case the first part is the home directory.
resolveWorkingDirectory :: FilePath -> Maybe String -> (FilePath, Maybe String)
resolveWorkingDirectory home Nothing = (home, Nothing)
resolveWorkingDirectory home (Just named) = case named of
  "~" -> (home, Nothing)
  '~' : '/' : rest -> (home </> rest, Nothing)
  '~' : _ -> (home, Just ("the working directory " ++ show named ++ " names the home directory of another user, which is not supported"))
  _
    | isAbsolute named -> (named, Nothing)
    | otherwise -> (home, Just ("the working directory " ++ show named ++ " is not an absolute path, and does not start with ~"))

-- Everything at the start -----------------------------------------------------

-- | What Simula takes from the configuration for now.
data Settings = Settings
  { settingsConfiguration :: Configuration,
    -- | The directory which the programs which Simula starts begin in
    settingsWorkingDirectory :: FilePath
  }

-- | Reads the configuration as the environment says, and makes the settings. The
-- notes are what is to be told to the user.
loadSettings :: IO (Settings, [String])
loadSettings = do
  home <- getHomeDirectory
  xdg <- lookupEnv "XDG_CONFIG_HOME"
  loadSettingsFrom xdg home

-- | The same, given @XDG_CONFIG_HOME@ and the home directory. Without a configuration
-- file, one is made with the defaults, and read. A file which cannot be made or read,
-- a path which is wrong and a directory which is not there do not stop Simula: the
-- defaults, or the home directory, are used, and the notes say so.
loadSettingsFrom :: Maybe FilePath -> FilePath -> IO (Settings, [String])
loadSettingsFrom xdg home = do
  let directory = configDirectory xdg home
  loaded <- loadConfiguration directory
  (configuration, readNotes) <- case loaded of
    NoFile path -> do
      made <- generateConfiguration directory
      case made of
        Left reason -> pure (defaultConfiguration, ["There is no " ++ path ++ ", and it could not be made: " ++ reason ++ "; the defaults are used"])
        Right () -> do
          again <- loadConfiguration directory
          pure $ case again of
            Loaded _ found -> (found, ["Made " ++ path ++ " with the defaults", "Read " ++ path])
            NoFile _ -> (defaultConfiguration, ["Made " ++ path ++ " with the defaults, but it is gone; the defaults are used"])
            Failed _ reason -> (defaultConfiguration, ["Made " ++ path ++ " with the defaults, but could not read it; the defaults are used. " ++ reason])
    Loaded path found -> pure (found, ["Read " ++ path])
    Failed path reason -> pure (defaultConfiguration, ["Could not read " ++ path ++ "; the defaults are used. " ++ reason])
  let (wanted, pathNote) = resolveWorkingDirectory home (_workingDirectory configuration)
  exists <- doesDirectoryExist wanted
  let (startDirectory, existsNote)
        | exists = (wanted, Nothing)
        | otherwise = (home, Just ("the working directory " ++ show wanted ++ " does not exist"))
      -- A path which is wrong is told of first; the directory it would have named cannot be there
      notes =
        readNotes
          ++ map (++ "; the home directory is used") (maybeToList (pathNote <|> existsNote))
          ++ ["The programs which Simula starts begin in " ++ startDirectory]
  pure (Settings configuration startDirectory, notes)
