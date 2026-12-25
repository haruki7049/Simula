-- | The configuration file @config.dhall@, which lives in @$XDG_CONFIG_HOME/Simula@,
-- or @~/.config/Simula@ if that is not set.
--
-- The schema has only the fields which have an effect. It started from the one of
-- the original Simula (@SimulaVR/Simula@), but a configuration file of the original is
-- not read as it is: the key bindings are made of Dhall unions (see
-- 'KeyboardShortcut'), and the fields of features which are not made yet are not
-- there. A field is added with its feature. Only @_keyBindings@ is needed; the file
-- may leave out the others, which then have their defaults.
module Simula.Config
  ( -- * The schema
    Configuration (..),
    Layer (..),
    followsLayer,
    FollowView (..),
    WindowResolution (..),
    KeyboardShortcut (..),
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

    -- * The scale of the output
    resolveOutputScale,
    maxOutputScale,

    -- * The default resolution and scale of a window
    resolveDefaultWindowResolution,
    maxWindowSide,
    resolveDefaultWindowScale,

    -- * Everything at the start
    Settings (..),
    loadSettings,
    loadSettingsFrom,
    reloadSettingsFrom,
    configFilePath,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (IOException, SomeException, displayException, onException, try)
import Data.Char (isAlpha)
import Data.Functor.Identity (Identity (..))
import Data.List (intercalate)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Void (Void)
import Dhall (Encoder, FromDhall (..), InputSettings, InterpretOptions (..), ToDhall (..), auto, declared, defaultInputSettings, defaultInterpretOptions, embed, genericAutoWith, genericToDhallWith, inject, inputWithSettings, rootDirectory)
import Dhall.Core (Expr)
import Dhall.Core qualified
import Dhall.Src (Src)
import GHC.Generics (Generic)
import Lens.Family (set)
import Numeric.Natural (Natural)
import Simula.Keybinding (Action (..), Button (..), Direction (..), HoldBehavior (..), Modifier (..), Scale (..))
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, getHomeDirectory, removeFile, renameFile)
import System.Environment (lookupEnv)
import System.FilePath (isAbsolute, takeDirectory, (</>))
import System.IO (hClose, hSetEncoding, openTempFile, utf8)
import Wlroots.LayerShell qualified as Wlr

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

-- | The view which the layer surfaces that follow the head are put in, in degrees
-- from its center. It depends on the headset: the view of the eyes is smaller than
-- the field of view it has.
data FollowView = FollowView
  { -- | The angle from the center of the view to its top, and to its bottom, which a
    -- layer surface anchored to an edge goes to
    _height :: Double,
    -- | The same, from the center of the view to its left side and to its right side,
    -- which is as wide as a layer surface anchored to both sides is
    _width :: Double
  }
  deriving (Eq, Generic, Show)

-- | The size which a window has when it starts, in the units of its surface (its pixels
-- divided by the scale of the output). The fields are named @_width@ and @_height@ in
-- the file, as those of 'FollowView' are.
data WindowResolution = WindowResolution
  { _windowWidth :: Natural,
    _windowHeight :: Natural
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

-- | What the configuration file says.
data Configuration = Configuration
  { _keyBindings :: [KeyboardShortcut],
    -- | Where the programs which Simula starts begin. Not in the original.
    _workingDirectory :: Maybe String,
    -- | The names of the variables of the environment which the programs which Simula starts do
    -- not get: those by which a program finds the compositor which Simula runs under. None by
    -- default. Not in the original.
    _hiddenEnvironment :: [String],
    -- | The layers of the layer shell whose surfaces follow the head. Not in the
    -- original.
    _followLayers :: [Layer],
    -- | The view which those layers are put in. Not in the original.
    _followView :: FollowView,
    -- | What the keys which hold a button of the pointer, or a window, do: they hold
    -- while they are down, or one press holds and the next lets go. Not in the
    -- original.
    _holdBehavior :: HoldBehavior,
    -- | Whether the room is seen through the cameras of the headset, behind the windows.
    -- Off by default. Not in the original.
    _passthrough :: Bool,
    -- | How many pixels the clients are to draw for every unit of their windows, the
    -- same for all of the windows: 1 is as it was, 2 is twice as sharp, with a window
    -- which is as large in the room. A whole number between 1 and 'maxOutputScale'.
    -- Not in the original.
    _outputScale :: Natural,
    -- | The size which a window has when it starts, if the configuration says so: without
    -- it, the client of a window chooses its size. The original has it too, as a pair,
    -- and 900 by 900 without a file.
    _defaultWindowResolution :: Maybe WindowResolution,
    -- | How many times larger than its size a window is shown in the room, from the start:
    -- 1 is as it is. A number which is more than 0. The original has it too, as 1.
    _defaultWindowScale :: Double,
    -- | Whether the windows of X11 clients are served, by an X server (Xwayland) which is started
    -- when the first of them connects. On by default. Not in the original.
    _xwayland :: Bool
  }
  deriving (Eq, Generic, Show)

instance FromDhall Layer

instance FromDhall FollowView

instance FromDhall WindowResolution where
  autoWith _ = genericAutoWith windowResolutionOptions

-- | The fields of 'WindowResolution' are @_width@ and @_height@ in the file, and are
-- not called so in Haskell as the fields of 'FollowView' are.
windowResolutionOptions :: InterpretOptions
windowResolutionOptions = defaultInterpretOptions {fieldModifier = named}
  where
    -- _windowWidth is _width
    named field = case Text.stripPrefix (Text.pack "_window") field of
      Just rest -> Text.pack "_" <> Text.toLower (Text.take 1 rest) <> Text.drop 1 rest
      Nothing -> field

instance FromDhall KeyboardShortcut

instance FromDhall Configuration

instance ToDhall Layer

instance ToDhall FollowView

instance ToDhall WindowResolution where
  injectWith _ = genericToDhallWith windowResolutionOptions

instance ToDhall KeyboardShortcut

instance ToDhall Configuration

-- | What Simula uses without a configuration file. The key bindings are only those
-- of the actions which are done (see "Simula.Keybinding").
defaultConfiguration :: Configuration
defaultConfiguration =
  Configuration
    { _keyBindings =
        [ KeyboardShortcut [Meta] "KEY_BACKSPACE" TerminateWindow,
          KeyboardShortcut [Meta] "KEY_SLASH" (Shell "foot"),
          KeyboardShortcut [Meta] "KEY_ENTER" (Click ButtonLeft),
          KeyboardShortcut [Meta, Shift] "KEY_ENTER" (Click ButtonRight),
          KeyboardShortcut [Meta, Ctrl] "KEY_ENTER" (Click ButtonMiddle),
          KeyboardShortcut [Meta] "KEY_SPACE" (Hold ButtonLeft),
          KeyboardShortcut [Meta] "KEY_PAGEUP" (Scroll DirectionUp),
          KeyboardShortcut [Meta] "KEY_PAGEDOWN" (Scroll DirectionDown),
          KeyboardShortcut [Meta] "KEY_M" MoveWindow,
          KeyboardShortcut [Meta] "KEY_EQUAL" (ScaleWindow Larger),
          KeyboardShortcut [Meta] "KEY_MINUS" (ScaleWindow Smaller),
          KeyboardShortcut [Meta, Shift] "KEY_ESCAPE" Quit
        ],
      _workingDirectory = Nothing,
      _hiddenEnvironment = [],
      _followLayers = [Bottom, Top, Overlay],
      _followView = FollowView {_height = 15, _width = 25},
      _holdBehavior = WhileHeld,
      _passthrough = False,
      _outputScale = 1,
      _defaultWindowResolution = Nothing,
      _defaultWindowScale = 1,
      _xwayland = True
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
  Text.unlines (map Text.pack header) <> Text.pack "\n" <> body <> Text.pack "\n"
  where
    -- The unions are named by 'withDefaults', so that a binding reads Action.TerminateWindow
    -- and not the whole union with its name after it.
    body = Dhall.Core.pretty (foldl (\expr (name, found) -> nameType name found expr) (embed inject configuration) unions)
    header =
      [ "-- The configuration of Simula. Simula made this file with the defaults, as there was none.",
        "-- Change it as you like: Simula does not write it again.",
        "--",
        "-- The fields are some of those of the original Simula (https://github.com/SimulaVR/Simula),",
        "-- and a key binding is made differently (see below). The fields of the features which are",
        "-- not made yet are not here.",
        "--",
        "-- A key binding is the modifiers which are held, the name of the key and an action. The",
        "-- modifiers and the actions are the alternatives of the unions Modifier and Action, which",
        "-- Simula defines for this file (as it does Layer), so you need not write them. A name",
        "-- which does not exist is an error of types. Only the actions which are done",
        "-- can be named. Action.Shell runs a command of the shell: Action.Shell \"firefox\". The",
        "-- name of a key is KEY_ and the name of Godot: KEY_SLASH, KEY_F12.",
        "--",
        "-- _workingDirectory is where the programs which Simula starts begin. It is not in the",
        "-- original. `None Text` is the home directory; `Some \"~/work\"` is a directory in it. A path",
        "-- is absolute, or starts with ~ for the home directory.",
        "--",
        "-- _hiddenEnvironment are the names of the variables of the environment which the programs which",
        "-- Simula starts do not get. Simula runs under a compositor, which tells the programs it starts",
        "-- of itself with some variables; a program such as a bar which gets them would take Simula for",
        "-- that compositor, and show its workspaces. Simula does not know which they are: it hides only",
        "-- what is listed, and none by default. WAYLAND_DISPLAY and DISPLAY are always Simula's own. The",
        "-- variables which were seen to be told of the compositor under Simula are, for Hyprland and for sway:",
        "--",
        "--   _hiddenEnvironment = [ \"HYPRLAND_INSTANCE_SIGNATURE\", \"HYPRLAND_CMD\", \"SWAYSOCK\", \"I3SOCK\" ]",
        "--",
        "-- It is taken again when the file is read again, and the programs which are started after that",
        "-- do not get them. It is not in the original.",
        "--",
        "-- _followLayers are the layers of the layer shell (Background, Bottom, Top, Overlay) whose",
        "-- surfaces follow the head, like the visor of a helmet, a little behind it, and go where",
        "-- their anchors say in the view: a bar at the top stays at the top. It is not in the",
        "-- original. The surfaces of the other layers are put in front of you once, like a window.",
        "--",
        "-- The pointer is the ray which goes straight ahead from your head, and the window it points",
        "-- at has the keyboard focus. Action.Click Button.Left (also Middle and Right) presses a button",
        "-- and lets it go; Action.Hold Button.Left holds it down; Action.Scroll Direction.Up (also",
        "-- Down, Left and Right) turns the wheel by a step; Action.MoveWindow holds the window under",
        "-- the pointer, which goes where your head points, at the same distance from you;",
        "-- Action.ScaleWindow Scale.Larger (or Smaller) scales it by a tenth; Action.Quit quits Simula.",
        "--",
        "-- _holdBehavior is what the keys of Action.Hold and Action.MoveWindow do: HoldBehavior.WhileHeld",
        "-- holds while the key is down, and HoldBehavior.Toggle holds from one press to the next. It",
        "-- is not in the original.",
        "--",
        "-- _passthrough shows the room through the cameras of the headset, behind the windows, if the",
        "-- OpenXR runtime can (alpha blend mode). It is False by default, which leaves the room black.",
        "-- It is experimental, and not in the original.",
        "--",
        "-- _outputScale is how many pixels the clients draw for every unit of their windows: 1 is",
        "-- as it was, and 2 makes what they draw twice as sharp in the headset, with windows which",
        "-- are as large in the room. It is a whole number between 1 and 4, the same for every window,",
        "-- and costs more with every step, as a window has that many times as many pixels in each",
        "-- direction. It is not in the original.",
        "--",
        "-- _defaultWindowResolution is the size which a window has when it starts, in the units of its",
        "-- surface (its pixels divided by _outputScale): Some { _width = 900, _height = 900 }. A client",
        "-- may take another size later. `None { _width : Natural, _height : Natural }` leaves the size",
        "-- to the client. Both are between 1 and 16384. The original has it as a pair.",
        "--",
        "-- _defaultWindowScale is how many times larger than its size a window is shown in the room,",
        "-- from the start: 1.0 is as it is, and 2.0 makes it twice as large without more pixels. It is a",
        "-- number which is more than 0. Scaling a window with its keys goes on from there.",
        "--",
        "-- _xwayland is whether the windows of X11 clients are shown: Simula runs an X server (Xwayland) for",
        "-- them, which is started when the first one connects, and tells the programs which it starts",
        "-- (DISPLAY). It is True by default. It is not in the original.",
        "--",
        "-- _followView is the view which those surfaces are put in, in degrees from the center of",
        "-- your view. _height is the angle to its top and to its bottom: a bar anchored to the top is",
        "-- put at that angle above the center. Make it smaller to bring the bars nearer to the",
        "-- middle, if the headset hides the edges of the view. _width is the same to its left and to",
        "-- its right. A bar which is anchored to both sides, which asks for a width of 0, is as wide",
        "-- as that view: make it smaller if the ends of such a bar are hard to see. Both are",
        "-- between 1 and 80. It is not in the original."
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

-- | The text of a configuration file with the unions @Modifier@, @Action@ and
-- @Layer@, which the file may use without defining them, and with the fields which
-- the file may leave out. A file which defines a union of its own, as the files which
-- Simula made before did, keeps its definition.
--
-- The fields of the file take the place of the defaults, so a file which has no
-- @_workingDirectory@ is taken to have @None Text@, one which has no @_hiddenEnvironment@ is taken
-- to hide none, and one which has no @_followLayers@, @_followView@, @_holdBehavior@, @_passthrough@, @_outputScale@,
-- @_defaultWindowResolution@, @_defaultWindowScale@ or @_xwayland@ is taken to have those of
-- 'defaultConfiguration'.
withDefaults :: Text -> Text
withDefaults contents =
  Text.concat
    [ typeDefinitions,
      Text.pack ("{ _workingDirectory = None Text, _hiddenEnvironment = [] : List Text, _followLayers = " ++ followLayersText ++ ", _followView = { _height = " ++ show (_height (_followView defaultConfiguration)) ++ ", _width = " ++ show (_width (_followView defaultConfiguration)) ++ " }, _holdBehavior = HoldBehavior." ++ show (_holdBehavior defaultConfiguration) ++ ", _passthrough = " ++ (if _passthrough defaultConfiguration then "True" else "False") ++ ", _outputScale = " ++ show (_outputScale defaultConfiguration) ++ ", _defaultWindowResolution = None { _width : Natural, _height : Natural }, _defaultWindowScale = " ++ show (_defaultWindowScale defaultConfiguration) ++ ", _xwayland = " ++ (if _xwayland defaultConfiguration then "True" else "False") ++ " }\n  // ("),
      contents,
      -- A comment at the end of the file would take the bracket along with it
      Text.pack "\n  )\n"
    ]

-- | The unions of the configuration, named, as the @let@ bindings which come before
-- an expression.
typeDefinitions :: Text
typeDefinitions =
  Text.unlines
    ([Text.pack ("let " ++ name ++ " = ") <> Dhall.Core.pretty found | (name, found) <- unions] ++ [Text.pack "in"])

-- | The unions of the configuration with their names, in the order in which they are
-- defined and named. The unions which an action holds come first, and the type of the
-- action has their names, as the file has it.
unions :: [(String, Expr Src Void)]
unions =
  inner
    ++ [ ("Modifier", declared (inject :: Encoder Modifier)),
         ("HoldBehavior", declared (inject :: Encoder HoldBehavior)),
         ("Action", foldl (\expr (name, found) -> nameType name found expr) (declared (inject :: Encoder Action)) inner),
         ("Layer", declared (inject :: Encoder Layer))
       ]
  where
    inner =
      [ ("Button", declared (inject :: Encoder Button)),
        ("Direction", declared (inject :: Encoder Direction)),
        ("Scale", declared (inject :: Encoder Scale))
      ]

-- | Puts the name in the place of the type wherever the type is in the expression, so
-- that it reads @Action.Click@ and not the whole union with its name after it.
nameType :: String -> Expr Src Void -> Expr Src Void -> Expr Src Void
nameType name found = go
  where
    target = Dhall.Core.denote found :: Expr Void Void
    go expr
      | (Dhall.Core.denote expr :: Expr Void Void) == target = Dhall.Core.Var (Dhall.Core.V (Text.pack name) 0)
      | otherwise = runIdentity (Dhall.Core.subExpressions (Identity . go) expr)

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

-- The scale of the output -----------------------------------------------------

-- | The largest scale which the configuration may ask for.
maxOutputScale :: Int
maxOutputScale = 4

-- | The scale which the configuration asks for, held between 1 and 'maxOutputScale'.
-- The second part is what is wrong with it, if anything is, in which case the first
-- part is the nearest scale which is allowed.
resolveOutputScale :: Natural -> (Int, Maybe String)
resolveOutputScale asked
  | asked < 1 = (1, Just ("_outputScale " ++ show asked ++ " is below 1"))
  | asked > fromIntegral maxOutputScale = (maxOutputScale, Just ("_outputScale " ++ show asked ++ " is above " ++ show maxOutputScale))
  | otherwise = (fromIntegral asked, Nothing)

-- The default resolution of a window ------------------------------------------

-- | The largest width or height which the configuration may ask a window for.
maxWindowSide :: Int
maxWindowSide = 16384

-- | The size which the configuration asks a window to start with: nothing when it asks
-- for none. A side which is not between 1 and 'maxWindowSide' is not used: the first
-- part is then nothing, so that the client chooses, and the second part says what is
-- wrong.
resolveDefaultWindowResolution :: Maybe WindowResolution -> (Maybe (Int, Int), Maybe String)
resolveDefaultWindowResolution Nothing = (Nothing, Nothing)
resolveDefaultWindowResolution (Just (WindowResolution width height))
  | invalid width || invalid height =
      ( Nothing,
        Just ("_defaultWindowResolution " ++ show width ++ " by " ++ show height ++ " has a side which is not between 1 and " ++ show maxWindowSide)
      )
  | otherwise = (Just (fromIntegral width, fromIntegral height), Nothing)
  where
    invalid side = side < 1 || side > fromIntegral maxWindowSide

-- | The scale which the configuration asks a window to start with. A number which is more
-- than 0 is taken as it is. Another one (0, a negative number, one which is not a number,
-- or one which is too large or too small for the engine) is not: the first part is then 1,
-- and the second part says what is wrong.
resolveDefaultWindowScale :: Double -> (Float, Maybe String)
resolveDefaultWindowScale asked
  | scale > 0 && not (isInfinite scale) = (scale, Nothing)
  | otherwise = (1, Just ("_defaultWindowScale " ++ show asked ++ " is not a number which is more than 0"))
  where
    scale = realToFrac asked :: Float

-- Everything at the start -----------------------------------------------------

-- | What Simula takes from the configuration for now.
data Settings = Settings
  { settingsConfiguration :: Configuration,
    -- | The directory which the programs which Simula starts begin in
    settingsWorkingDirectory :: FilePath,
    -- | The scale of the output, between 1 and 'maxOutputScale'
    settingsOutputScale :: Int,
    -- | The size which a window starts with, if the configuration names one: the client
    -- of a window chooses its size without it
    settingsDefaultWindowSize :: Maybe (Int, Int),
    -- | How many times larger than its size a window is shown in the room, from the start
    settingsDefaultWindowScale :: Float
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
  settingsFrom home configuration readNotes

-- | Makes the settings of a configuration which was read; the notes before the ones about the
-- settings are given.
settingsFrom :: FilePath -> Configuration -> [String] -> IO (Settings, [String])
settingsFrom home configuration readNotes = do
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
          ++ map (++ "; the scale " ++ show scale ++ " is used") (maybeToList scaleNote)
          ++ map (++ "; the clients choose the size of their windows") (maybeToList sizeNote)
          ++ ["The windows start at " ++ show width ++ " by " ++ show height | Just (width, height) <- [windowSize]]
          ++ map (++ "; the scale 1.0 is used") (maybeToList windowScaleNote)
          ++ ["The windows start at a scale of " ++ show windowScale | windowScale /= 1]
      (scale, scaleNote) = resolveOutputScale (_outputScale configuration)
      (windowSize, sizeNote) = resolveDefaultWindowResolution (_defaultWindowResolution configuration)
      (windowScale, windowScaleNote) = resolveDefaultWindowScale (_defaultWindowScale configuration)
  pure (Settings configuration startDirectory scale windowSize windowScale, notes)

-- | The path of the configuration file, given @XDG_CONFIG_HOME@ and the home directory.
configFilePath :: Maybe FilePath -> FilePath -> FilePath
configFilePath xdg home = configDirectory xdg home </> configFileName

-- | Reads the configuration file again while Simula runs. Unlike 'loadSettingsFrom' it makes
-- no file and falls back to no defaults: Left is why the file could not be used, in which case
-- the settings which run are to be kept.
reloadSettingsFrom :: Maybe FilePath -> FilePath -> IO (Either String (Settings, [String]))
reloadSettingsFrom xdg home = do
  loaded <- loadConfiguration (configDirectory xdg home)
  case loaded of
    NoFile path -> pure (Left ("There is no " ++ path))
    Failed path reason -> pure (Left ("Could not read " ++ path ++ ". " ++ reason))
    Loaded path configuration -> Right <$> settingsFrom home configuration ["Read " ++ path ++ " again"]
