-- | The configuration file @config.dhall@, which lives in @$XDG_CONFIG_HOME/Simula@,
-- or @~/.config/Simula@ if that is not set.
--
-- The schema comes from the original Simula (@SimulaVR/Simula@), with changes, so
-- that a configuration file of the original is not read as it is: the key bindings
-- are made of Dhall unions (see 'KeyboardShortcut'). There is one more field,
-- @_workingDirectory@, which says where the programs which Simula starts begin. The
-- file may leave it out; it is then taken to be @None Text@.
--
-- Every field of the schema is read and checked, but only @_workingDirectory@,
-- @_keyBindings@, @_followLayers@, @_followViewAngle@ and @_followViewWidthAngle@ have an effect for now: the rest is for features which are not
-- made yet.
module Simula.Config
  ( -- * The schema
    Configuration (..),
    Layer (..),
    followsLayer,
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
import Data.List (intercalate)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Dhall (Encoder, FromDhall, InputSettings, ToDhall, auto, declared, defaultInputSettings, embed, inject, inputWithSettings, rootDirectory)
import Dhall.Core qualified
import GHC.Generics (Generic)
import Simula.Keybinding (Action (..), Modifier (..))
import Wlroots.LayerShell qualified as Wlr
import Lens.Family (set)
import Numeric.Natural (Natural)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getHomeDirectory, removeFile, renameFile)
import System.Environment (lookupEnv)
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.IO (hClose, hSetEncoding, openTempFile, utf8)

-- The schema ------------------------------------------------------------------

-- | A layer of the layer shell, from the farthest to the nearest. In the
-- configuration it is a Dhall union, so that a name which does not exist is an error
-- of types.
data Layer = Background | Bottom | Top | Overlay
  deriving (Eq, Show, Generic)

-- | Whether a surface in the layer follows the head, given the layers which do.
followsLayer :: [Layer] -> Wlr.Layer -> Bool
followsLayer followed layer = toLayer layer `elem` followed
  where
    toLayer Wlr.Background = Background
    toLayer Wlr.Bottom = Bottom
    toLayer Wlr.Top = Top
    toLayer Wlr.Overlay = Overlay

-- | Where the starting apps go. Each is a shell command, or a special command.
data StartingApps = StartingApps
  { _center :: Maybe String,
    _right :: Maybe String,
    _bottom :: Maybe String,
    _left :: Maybe String,
    _top :: Maybe String
  }
  deriving (Eq, Generic, Show)

-- | A key with the modifiers which are held with it, and what it does. The
-- modifiers and the action are Dhall unions, so that a name which does not exist
-- is an error of types; the name of the key is text, as there are too many keys
-- for a union.
data KeyboardShortcut = KeyboardShortcut
  { _keyModifiers :: [Modifier],
    _key :: String,
    _keyAction :: Action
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
    _workingDirectory :: Maybe String,
    -- | The layers of the layer shell whose surfaces follow the head. Not in the
    -- original.
    _followLayers :: [Layer],
    -- | The angle in degrees from the center of the view to its top, and to its
    -- bottom, which a layer surface anchored to an edge goes to. It depends on the
    -- headset: the view of the eyes is not as tall as the field of view it has. Not in
    -- the original.
    _followViewAngle :: Double,
    -- | The same, from the center of the view to its left side and to its right side,
    -- which is as wide as a layer surface anchored to both sides is. Not in the
    -- original.
    _followViewWidthAngle :: Double
  }
  deriving (Eq, Generic, Show)

instance FromDhall Layer

instance FromDhall StartingApps

instance FromDhall KeyboardShortcut

instance FromDhall KeyboardRemapping

instance FromDhall Configuration

instance ToDhall Layer

instance ToDhall StartingApps

instance ToDhall KeyboardShortcut

instance ToDhall KeyboardRemapping

instance ToDhall Configuration

-- | What Simula uses without a configuration file: the defaults of the original,
-- except for the backend, as only OpenXR is left, and for the key bindings, which
-- are only those of the actions which are done (see "Simula.Keybinding").
defaultConfiguration :: Configuration
defaultConfiguration =
  Configuration
    { _backend = "OpenXR",
      _startingApps = StartingApps Nothing Nothing Nothing Nothing Nothing,
      _defaultWindowResolution = Just (900, 900),
      _defaultWindowScale = 1.0,
      _mouseSensitivityScaler = 1.0,
      _keyBindings =
        [ KeyboardShortcut [Meta] "KEY_BACKSPACE" TerminateWindow,
          KeyboardShortcut [Meta] "KEY_SLASH" (Shell "foot")
        ],
      _keyRemappings = [],
      _environmentDefault = "AllSkyFree_Sky_EpicBlueSunset_Equirect.png",
      _scenes = [],
      _workingDirectory = Nothing,
      _followLayers = [Bottom, Top, Overlay],
      _followViewAngle = 15,
      _followViewWidthAngle = 25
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
  Text.unlines (map Text.pack header) <> Text.pack "\n" <> typeDefinitions <> body <> Text.pack "\n"
  where
    -- The unions are named once at the top, so that a binding reads Action.TerminateWindow
    -- and not the whole union with its name after it.
    named :: (Encoder a) -> String -> Text -> Text
    named encoder name = Text.replace (Dhall.Core.pretty (declared encoder)) (Text.pack name)
    body = named (inject :: Encoder Layer) "Layer" (named (inject :: Encoder Action) "Action" (named (inject :: Encoder Modifier) "Modifier" (Dhall.Core.pretty (embed inject configuration))))
    typeDefinitions =
      Text.unlines
        [ Text.pack "let Modifier = " <> Dhall.Core.pretty (declared (inject :: Encoder Modifier)),
          Text.pack "let Action = " <> Dhall.Core.pretty (declared (inject :: Encoder Action)),
          Text.pack "let Layer = " <> Dhall.Core.pretty (declared (inject :: Encoder Layer)),
          Text.pack "in"
        ]
    header =
      [ "-- The configuration of Simula. Simula made this file with the defaults, as there was none.",
        "-- Change it as you like: Simula does not write it again.",
        "--",
        "-- The fields are those of the original Simula (https://github.com/SimulaVR/Simula), but a key",
        "-- binding is made differently (see below). Every field is read and checked, but only",
        "-- _workingDirectory, _keyBindings, _followLayers, _followViewAngle and _followViewWidthAngle have an effect so far.",
        "--",
        "-- A key binding is the modifiers which are held, the name of the key and an action. The",
        "-- modifiers and the actions are the alternatives of the unions Modifier and Action below,",
        "-- so a name which does not exist is an error of types. Only the actions which are done",
        "-- can be named. Action.Shell runs a command of the shell: Action.Shell \"firefox\". The",
        "-- name of a key is KEY_ and the name of Godot: KEY_SLASH, KEY_F12.",
        "--",
        "-- _workingDirectory is where the programs which Simula starts begin. It is not in the",
        "-- original. `None Text` is the home directory; `Some \"~/work\"` is a directory in it. A path",
        "-- is absolute, or starts with ~ for the home directory.",
        "--",
        "-- _followLayers are the layers of the layer shell (Background, Bottom, Top, Overlay) whose",
        "-- surfaces follow the head, like the visor of a helmet, a little behind it, and go where",
        "-- their anchors say in the view: a bar at the top stays at the top. It is not in the",
        "-- original. The surfaces of the other layers are put in front of you once, like a window.",
        "--",
        "-- _followViewAngle is the angle in degrees from the center of your view to its top and",
        "-- to its bottom: a bar anchored to the top is put at that angle above the center. Make it",
        "-- smaller to bring the bars nearer to the middle, if the headset hides the edges of the",
        "-- view. It is between 1 and 80. It is not in the original.",
        "--",
        "-- _followViewWidthAngle is the same from the center of your view to its left and to its",
        "-- right. A bar which is anchored to both sides, which asks for a width of 0, is as wide as",
        "-- that view: make it smaller if the ends of such a bar are hard to see. It is between 1",
        "-- and 80. It is not in the original."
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
-- The fields of the file take the place of these, so a file which has no
-- @_workingDirectory@ is taken to have @None Text@, and one which has no
-- @_followLayers@, @_followViewAngle@ or @_followViewWidthAngle@ is taken to have those of
-- 'defaultConfiguration'.
withDefaults :: Text -> Text
withDefaults contents =
  Text.concat
    [ Text.pack ("{ _workingDirectory = None Text, _followLayers = " ++ followLayersText ++ ", _followViewAngle = " ++ show (_followViewAngle defaultConfiguration) ++ ", _followViewWidthAngle = " ++ show (_followViewWidthAngle defaultConfiguration) ++ " }\n  // ("),
      contents,
      -- A comment at the end of the file would take the bracket along with it
      Text.pack "\n  )\n"
    ]

-- | The default of @_followLayers@, as Dhall.
followLayersText :: String
followLayersText = "[" ++ intercalate ", " [union ++ "." ++ show layer | layer <- _followLayers defaultConfiguration] ++ "]"
  where
    union = Text.unpack (Dhall.Core.pretty (declared (inject :: Encoder Layer)))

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
