-- | How the @Simula@ node starts, decided from the environment.
--
-- The original Simula does not start VR when @RUNNING_UNDER_RR@ or @DEBUG@ is
-- set; it then runs as a desktop application only.
module Simula.Launch
  ( Launch (..),
    decide,
    startsCompositor,
    capturesMouse,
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
