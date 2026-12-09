{-# LANGUAGE ForeignFunctionInterface #-}

-- | The @keyboard-shortcuts-inhibit@ protocol, as a client of the compositor which
-- the program runs under. A client which has an inhibitor, and the focus, keeps the
-- compositor from taking the keys and the mouse buttons for its own shortcuts, so
-- that a program which is used with a headset on gets all of them.
--
-- The display and the surface are those of the window of the program, which the
-- engine makes; this module only talks to the compositor through them.
module Wlroots.ShortcutsInhibit
  ( Shortcuts,
    shortcutsNew,
    shortcutsInhibit,
    shortcutsRelease,
  )
where

import Control.Monad.IO.Class (MonadIO (..))
import Foreign.C.Types (CInt (..))
import Foreign.Ptr (Ptr)

-- | What is needed to ask for an inhibitor: a seat and the manager of inhibitors.
data Shortcuts

foreign import ccall unsafe "hswlr_shortcuts_new"
  c_shortcutsNew :: Ptr () -> IO (Ptr Shortcuts)

-- | Looks for the manager of inhibitors and a seat on the @wl_display@. Null if the
-- compositor has no such protocol.
shortcutsNew :: (MonadIO m) => Ptr () -> m (Ptr Shortcuts)
shortcutsNew display = liftIO (c_shortcutsNew display)

foreign import ccall unsafe "hswlr_shortcuts_inhibit"
  c_shortcutsInhibit :: Ptr Shortcuts -> Ptr () -> IO CInt

-- | Asks the compositor to leave the shortcuts to the @wl_surface@ while it has the
-- focus, and waits for its answer. True if the inhibitor is in force already; if the
-- surface does not have the focus yet, it is when it does. Asking again while an
-- inhibitor is there asks nothing new, and gives its state.
shortcutsInhibit :: (MonadIO m) => Ptr Shortcuts -> Ptr () -> m Bool
shortcutsInhibit shortcuts surface = liftIO ((/= 0) <$> c_shortcutsInhibit shortcuts surface)

foreign import ccall unsafe "hswlr_shortcuts_release"
  c_shortcutsRelease :: Ptr Shortcuts -> IO ()

-- | Gives the shortcuts back to the compositor.
shortcutsRelease :: (MonadIO m) => Ptr Shortcuts -> m ()
shortcutsRelease = liftIO . c_shortcutsRelease
