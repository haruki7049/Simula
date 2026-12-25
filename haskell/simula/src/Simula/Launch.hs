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

-- | Decides from whether @SIMULA_DEBUG@ has @smoke@, and the values of
-- @RUNNING_UNDER_RR@ and @DEBUG@.
--
-- Like the original, a variable counts as set whatever its value is.
decide ::
  -- | Whether @SIMULA_DEBUG@ has @smoke@
  Bool ->
  -- | @RUNNING_UNDER_RR@
  Maybe String ->
  -- | @DEBUG@
  Maybe String ->
  Launch
decide smoke underRr debug
  | smoke = Smoke
  | Just _ <- underRr = DesktopOnly
  | Just _ <- debug = DesktopOnly
  | otherwise = WithVR

-- | Whether the Wayland compositor runs. It needs a Vulkan renderer, which a run
-- without a window, such as the smoke test, has not.
startsCompositor :: Launch -> Bool
startsCompositor launch = launch /= Smoke

-- | Whether the mouse is captured from the start, given whether the headset is
-- running and whether the game runs on the headless display server. A player who
-- wears a headset cannot see the mouse, so it is captured then; on the headless
-- display server there is no desktop whose keys the game would take, so it is
-- captured as well, and the key bindings work from the start. On the desktop it is
-- left alone.
capturesMouse :: Launch -> Bool -> Bool -> Bool
capturesMouse launch headsetRunning headless =
  startsCompositor launch && (headless || (launch == WithVR && headsetRunning))

-- | The environment of a client which Simula starts: the environment of Simula, with
-- the display of Simula in the place of its own, and without the variables which the
-- configuration names (@_hiddenEnvironment@). What a variable of the compositor which
-- Simula runs under tells a client (the Hyprland of @HYPRLAND_INSTANCE_SIGNATURE@, the
-- sway of @SWAYSOCK@) is that compositor, and a client such as a bar would take Simula for
-- it and show its workspaces. Which variables those are is not for Simula to know, so it
-- hides only what the configuration lists.
clientEnvironment ::
  -- | The names of the variables to leave out (@_hiddenEnvironment@)
  [String] ->
  -- | The name of the socket of Simula
  String ->
  -- | The display of the X server of Simula (@:1@), if it has one; an X11 client then finds it, and
  -- not the X server which Simula may be running under
  Maybe String ->
  -- | The environment of Simula
  [(String, String)] ->
  [(String, String)]
clientEnvironment hiddenNames socket xDisplay environment =
  ("WAYLAND_DISPLAY", socket) : maybe id (\display -> (("DISPLAY", display) :)) xDisplay (filter (\(name, _) -> name `notElem` hidden) environment)
  where
    hidden = "WAYLAND_DISPLAY" : hiddenNames ++ ["DISPLAY" | Just _ <- [xDisplay]]
