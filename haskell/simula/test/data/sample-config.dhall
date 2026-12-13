-- A configuration file for the tests: the key bindings of this Simula, in Dhall unions.

let Modifier = < Meta | Shift | Alt | Ctrl >

let Button = < Left | Middle | Right >

let Direction = < Up | Down | Left | Right >

let Scale = < Larger | Smaller >

let Action =
  < TerminateWindow
  | Shell : Text
  | Click : Button
  | Hold : Button
  | Scroll : Direction
  | MoveWindow
  | ScaleWindow : Scale
  | Quit
  >

let Configuration =
  { _keyBindings = [ { _keyModifiers = [ Modifier.Meta ], _key = "KEY_BACKSPACE", _keyAction = Action.TerminateWindow }
                   , { _keyModifiers = [ Modifier.Meta ], _key = "KEY_SLASH", _keyAction = Action.Shell "foot" }
                   , { _keyModifiers = [ Modifier.Meta, Modifier.Shift ], _key = "KEY_BACKSPACE", _keyAction = Action.TerminateWindow }
                   , { _keyModifiers = [ Modifier.Meta ], _key = "KEY_K", _keyAction = Action.Shell "firefox -new-window" }
                   ]
  }

in Configuration
