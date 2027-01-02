-- | The configuration files which the tests give the game. The unions are the ones which Simula
-- defines for the file.
module Simula.E2E.Configurations
  ( xwaylandOffConfiguration,
    scaleConfiguration,
    resolutionConfiguration,
    launcherConfiguration,
    directFirefoxConfiguration,
    clickingFirefoxConfiguration,
    scaledFirefoxConfiguration,
    grabbingFirefoxConfiguration,
  )
where

-- | A configuration file which turns the X server off.
xwaylandOffConfiguration :: String
xwaylandOffConfiguration =
  unlines
    [ "{ _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = \"KEY_SLASH\", _keyAction = Action.Shell \"foot\" } ]",
      ", _xwayland = False",
      "}"
    ]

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
