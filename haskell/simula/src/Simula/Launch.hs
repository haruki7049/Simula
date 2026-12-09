-- | How the @Simula@ node starts, decided from the environment, and the environment
-- of the clients which it starts.
--
-- The original Simula does not start VR when @RUNNING_UNDER_RR@ or @DEBUG@ is
-- set; it then runs as a desktop application only.
module Simula.Launch
  ( Launch (..),
    decide,
    startsCompositor,
    capturesMouse,
    clientEnvironment,
  )
where

-- | What the node does at @_ready@.
data Launch
  = -- | Render to the headset, and mirror it to the window.
    WithVR
  | -- | Do not touch OpenXR; only the desktop camera is used.
    DesktopOnly
  | -- | Build the scene without a headset, check it and quit.
    Smoke
  deriving (Eq, Show)

-- | Decides from the values of @SIMULA_SMOKE@, @RUNNING_UNDER_RR@ and @DEBUG@.
--
-- Like the original, a variable counts as set whatever its value is, except
-- that only @SIMULA_SMOKE=1@ turns the smoke test on.
decide ::
  -- | @SIMULA_SMOKE@
  Maybe String ->
  -- | @RUNNING_UNDER_RR@
  Maybe String ->
  -- | @DEBUG@
  Maybe String ->
  Launch
decide smoke underRr debug
  | smoke == Just "1" = Smoke
  | Just _ <- underRr = DesktopOnly
  | Just _ <- debug = DesktopOnly
  | otherwise = WithVR

-- | Whether the Wayland compositor runs. It needs a Vulkan renderer, which a run
-- without a window, such as the smoke test, has not.
startsCompositor :: Launch -> Bool
startsCompositor launch = launch /= Smoke

-- | Whether the mouse is captured from the start, given whether the headset is
-- running. A player who wears one cannot see the mouse, so it is captured then;
-- on the desktop it is left alone.
capturesMouse :: Launch -> Bool -> Bool
capturesMouse launch headsetRunning = launch == WithVR && headsetRunning

-- | The environment of a client which Simula starts: the environment of Simula, with
-- the display of Simula in the place of its own, and without the variable by which a
-- client finds the Hyprland that Simula may be running under. A client such as a bar
-- would take Simula for that Hyprland, and show its workspaces.
clientEnvironment ::
  -- | The name of the socket of Simula
  String ->
  -- | The environment of Simula
  [(String, String)] ->
  [(String, String)]
clientEnvironment socket environment =
  ("WAYLAND_DISPLAY", socket) : filter (\(name, _) -> name `notElem` hidden) environment
  where
    hidden = ["WAYLAND_DISPLAY", "HYPRLAND_INSTANCE_SIGNATURE"]
