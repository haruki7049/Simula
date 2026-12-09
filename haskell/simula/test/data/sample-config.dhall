-- A configuration file for the tests: the fields of the original, with the key bindings of this Simula.

let Modifier = < Meta | Shift | Alt | Ctrl >

let Action = < LaunchTerminal | TerminateWindow | Shell : Text >

let Configuration =
    -- Simula can handle up to 5 default starting apps (parsed as shell commands).
    -- You can also use the following special commands:
    --   "launchTerminal" to launch the default terminal
    --   "launchHMDWebcam" to launch the HMD webcam view
    --   "launchUsageInstructions" to launch Simula's usage instructions
    -- To omit launching an app in a spot, use `None Text` instead of `Some "cmd"`.
  {   _backend = "OpenXR"
  ,   _startingApps = { _center = Some "launchTerminal"
                      , _right  = None Text
                      , _bottom = None Text
                      , _left   = None Text
                      , _top    = None Text
                      }
  , _defaultWindowResolution = Some { _1 = 900, _2 = 900 } -- New windows default this (typically square) resolution
                                                           -- Set to `None { _1 : Natural, _2 : Natural }` for windows to launch with their default (typically non-square) resolutions

  , _defaultWindowScale      = 1.0 : Double                -- In addition to resolution, apps can be scaled up or down by this factor upon launch
  , _mouseSensitivityScaler  = 1.00 : Double
  , _keyBindings             = [ { _keyModifiers = [ Modifier.Meta ], _key = "KEY_BACKSPACE", _keyAction = Action.TerminateWindow }
                              , { _keyModifiers = [ Modifier.Meta ], _key = "KEY_SLASH", _keyAction = Action.LaunchTerminal }
                              , { _keyModifiers = [ Modifier.Meta, Modifier.Shift ], _key = "KEY_BACKSPACE", _keyAction = Action.TerminateWindow }
                              , { _keyModifiers = [ Modifier.Meta ], _key = "KEY_K", _keyAction = Action.Shell "firefox -new-window" }
                              ]

    , _keyRemappings         = [ -- Simula allows you to remap keys (`KEY_*`). For example, remapping `KEY_HYPER_L` to `KEY_ESCAPE`:
                                 -- { _keyOriginal =  "KEY_HYPER_L" , _keyMappedTo = "KEY_ESCAPE" }
                                 --
                                 -- If you'd like to disable a key, map it to `KEY_NULL`, as in
                                 -- , { _keyOriginal =  "KEY_ESCAPE" , _keyMappedTo = "KEY_NULL" }
                               ] : List { _keyOriginal : Text, _keyMappedTo : Text }
  -- Environments must be local to Simula's root directory
  , _environmentDefault    = "AllSkyFree_Sky_EpicBlueSunset_Equirect.png"
  , _scenes = [] : List Text
  }

in Configuration
