{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Outputs, which give the clients a @wl_output@. Many clients refuse to start
-- without one, because they want to know how large the screen is. Nothing is
-- drawn on an output here: a compositor which shows its windows in something else,
-- such as a game, only reports the size of that.
module Wlroots.Output
  ( Backend,
    headlessBackendCreate,
    backendStart,
    backendDestroy,
    Output,
    outputCreate,
    outputResize,
    outputSetScale,
    outputScale,
  )
where

#include <wlr/backend/headless.h>
#include <wlr/types/wlr_output.h>

import Control.Monad.IO.Class (MonadIO (..))
import Foreign.C.Types (CBool (..), CFloat (..), CInt (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peekByteOff)
import Wlroots.Wayland (Display, EventLoop)

-- | @struct wlr_backend@, which makes the outputs. The headless one has none of
-- its own.
data Backend

-- | @struct wlr_output@
data Output

foreign import capi unsafe "wlr/backend/headless.h wlr_headless_backend_create"
  c_headlessBackendCreate :: Ptr EventLoop -> IO (Ptr Backend)

foreign import capi unsafe "wayland-server-core.h wl_display_get_event_loop"
  c_displayGetEventLoop :: Ptr Display -> IO (Ptr EventLoop)

headlessBackendCreate :: (MonadIO m) => Ptr Display -> m (Ptr Backend)
headlessBackendCreate display = liftIO $ c_displayGetEventLoop display >>= c_headlessBackendCreate

-- Safe: starting announces the outputs which the backend has, and emits signals.
foreign import ccall safe "wlr_backend_start"
  c_backendStart :: Ptr Backend -> IO CBool

backendStart :: (MonadIO m) => Ptr Backend -> m Bool
backendStart backend = liftIO $ (/= 0) <$> c_backendStart backend

foreign import ccall safe "wlr_backend_destroy"
  c_backendDestroy :: Ptr Backend -> IO ()

-- | Destroys the backend and its outputs. Do it before destroying the display.
backendDestroy :: (MonadIO m) => Ptr Backend -> m ()
backendDestroy a = liftIO (c_backendDestroy a)

foreign import capi safe "wlr/backend/headless.h wlr_headless_add_output"
  c_headlessAddOutput :: Ptr Backend -> CInt -> CInt -> IO (Ptr Output)

foreign import capi safe "wlr/types/wlr_output.h wlr_output_destroy"
  c_outputDestroy :: Ptr Output -> IO ()

foreign import capi safe "wlr/types/wlr_output.h wlr_output_create_global"
  c_outputCreateGlobal :: Ptr Output -> Ptr Display -> IO ()

foreign import capi unsafe "wlr/types/wlr_output.h wlr_output_state_init"
  c_stateInit :: Ptr () -> IO ()

foreign import capi unsafe "wlr/types/wlr_output.h wlr_output_state_finish"
  c_stateFinish :: Ptr () -> IO ()

foreign import capi unsafe "wlr/types/wlr_output.h wlr_output_state_set_enabled"
  c_stateSetEnabled :: Ptr () -> CBool -> IO ()

foreign import capi unsafe "wlr/types/wlr_output.h wlr_output_state_set_custom_mode"
  c_stateSetCustomMode :: Ptr () -> CInt -> CInt -> CInt -> IO ()

foreign import capi unsafe "wlr/types/wlr_output.h wlr_output_state_set_scale"
  c_stateSetScale :: Ptr () -> CFloat -> IO ()

-- Safe: a commit emits the signals of the output.
foreign import capi safe "wlr/types/wlr_output.h wlr_output_commit_state"
  c_outputCommitState :: Ptr Output -> Ptr () -> IO CBool

-- | Commits a state which the function fills in, to the output.
commit :: Ptr Output -> (Ptr () -> IO ()) -> IO Bool
commit output fill = allocaBytes #{size struct wlr_output_state} $ \state -> do
  c_stateInit state
  fill state
  ok <- c_outputCommitState output state
  c_stateFinish state
  pure (ok /= 0)

setMode :: Ptr Output -> CInt -> CInt -> IO Bool
setMode output width height = commit output $ \state -> do
  c_stateSetEnabled state 1
  -- 60 Hz, in millihertz
  c_stateSetCustomMode state width height 60000

-- | Makes an output of the given size, in pixels, which the clients see as a
-- @wl_output@. Nothing if it cannot be made.
outputCreate :: (MonadIO m) => Ptr Backend -> Ptr Display -> Int -> Int -> m (Maybe (Ptr Output))
outputCreate backend display width height = liftIO $ do
  output <- c_headlessAddOutput backend (fromIntegral width) (fromIntegral height)
  if output == nullPtr
    then pure Nothing
    else do
      ok <- setMode output (fromIntegral width) (fromIntegral height)
      if ok
        then c_outputCreateGlobal output display >> pure (Just output)
        else c_outputDestroy output >> pure Nothing

-- | Tells the clients that the output has another size.
outputResize :: (MonadIO m) => Ptr Output -> Int -> Int -> m Bool
outputResize output width height = liftIO $ setMode output (fromIntegral width) (fromIntegral height)

-- | Gives the output a scale, which the clients are told of (@wl_output.scale@, and
-- the fractional scale if they ask for it): how many pixels they are to draw for
-- every unit of their windows. The size of the output in pixels does not change.
-- False if the output refuses it.
outputSetScale :: (MonadIO m) => Ptr Output -> Float -> m Bool
outputSetScale output scale = liftIO $ commit output $ \state -> c_stateSetScale state (realToFrac scale)

-- | The scale of the output, 1 when none has been set.
outputScale :: (MonadIO m) => Ptr Output -> m Float
outputScale output = liftIO $ do
  scale <- peekByteOff output #{offset struct wlr_output, scale} :: IO CFloat
  pure (realToFrac scale)
