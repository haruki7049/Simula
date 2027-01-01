-- | The window which has the keyboard focus.
module Simula.Wayland.Focus
  ( focusWindow,
  )
where

import Control.Monad
  ( forM_,
    unless,
    when,
  )
import Godot.Core
  ( GodotM,
  )
import Simula.Wayland.InputMethod qualified as IME
import Simula.Wayland.Kinds
  ( setActivated,
  )
import Simula.Wayland.Types
  ( Server (..),
    State (..),
    Window (..),
    WindowId,
    findWindow,
    modifyState,
    readState,
    say,
  )
import UnliftIO.IORef
  ( readIORef,
  )
import Wlroots.Seat
  ( keyboardEnter,
  )

-- | Gives the keyboard focus to the window.
focusWindow :: Server -> WindowId -> GodotM ()
focusWindow w identifier = do
  s <- readState w
  unless (focused s == Just identifier) $
    forM_ (findWindow identifier (windows s)) $ \window -> do
      forM_ (focused s >>= (`findWindow` windows s)) $ \old ->
        setActivated old False
      setActivated window True
      when (debugKeys w) $ say ("[DEBUG] keyboard focus: window " ++ show identifier ++ " (was " ++ maybe "none" show (focused s) ++ ")")
      keyboardEnter (keyboard w) (windowSurface window)
      readIORef (inputMethod w) >>= mapM_ (`IME.relayFocus` Just (windowSurface window))
      modifyState w (\x -> x {focused = Just identifier, focusHistory = identifier : filter (/= identifier) (focusHistory x)})
