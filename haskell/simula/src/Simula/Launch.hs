-- | How the @Simula@ node starts, decided from the environment.
--
-- The original Simula does not start VR when @RUNNING_UNDER_RR@ or @DEBUG@ is
-- set; it then runs as a desktop application only.
module Simula.Launch
  ( Launch (..),
    decide,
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
