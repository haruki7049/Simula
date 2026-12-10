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

import Control.Monad.IO.Class (MonadIO (..))
import Foreign.C.Types (CBool (..), CFloat (..), CInt (..))
import Foreign.Ptr (Ptr, nullPtr)
import Wlroots.Wayland (Display)

-- | @struct wlr_backend@, which makes the outputs. The headless one has none of
-- its own.
data Backend

-- | @struct wlr_output@
data Output

foreign import ccall unsafe "hswlr_headless_backend_create"
  c_headlessBackendCreate :: Ptr Display -> IO (Ptr Backend)

headlessBackendCreate :: (MonadIO m) => Ptr Display -> m (Ptr Backend)
headlessBackendCreate a = liftIO (c_headlessBackendCreate a)

foreign import ccall unsafe "wlr_backend_start"
  c_backendStart :: Ptr Backend -> IO CBool

backendStart :: (MonadIO m) => Ptr Backend -> m Bool
backendStart backend = liftIO $ (/= 0) <$> c_backendStart backend

foreign import ccall safe "wlr_backend_destroy"
  c_backendDestroy :: Ptr Backend -> IO ()

-- | Destroys the backend and its outputs. Do it before destroying the display.
backendDestroy :: (MonadIO m) => Ptr Backend -> m ()
backendDestroy a = liftIO (c_backendDestroy a)

foreign import ccall unsafe "hswlr_output_create"
  c_outputCreate :: Ptr Backend -> Ptr Display -> CInt -> CInt -> IO (Ptr Output)

-- | Makes an output of the given size, in pixels, which the clients see as a
-- @wl_output@. Nothing if it cannot be made.
outputCreate :: (MonadIO m) => Ptr Backend -> Ptr Display -> Int -> Int -> m (Maybe (Ptr Output))
outputCreate backend display width height = liftIO $ do
  output <- c_outputCreate backend display (fromIntegral width) (fromIntegral height)
  pure (if output == nullPtr then Nothing else Just output)

foreign import ccall unsafe "hswlr_output_resize"
  c_outputResize :: Ptr Output -> CInt -> CInt -> IO CInt

-- | Tells the clients that the output has another size.
outputResize :: (MonadIO m) => Ptr Output -> Int -> Int -> m Bool
outputResize output width height =
  liftIO $
    (/= 0) <$> c_outputResize output (fromIntegral width) (fromIntegral height)

foreign import ccall unsafe "hswlr_output_set_scale"
  c_outputSetScale :: Ptr Output -> CFloat -> IO CInt

-- | Gives the output a scale, which the clients are told of (@wl_output.scale@, and
-- the fractional scale if they ask for it): how many pixels they are to draw for
-- every unit of their windows. The size of the output in pixels does not change.
-- False if the output refuses it.
outputSetScale :: (MonadIO m) => Ptr Output -> Float -> m Bool
outputSetScale output scale = liftIO $ (/= 0) <$> c_outputSetScale output (realToFrac scale)

foreign import ccall unsafe "hswlr_output_scale"
  c_outputScale :: Ptr Output -> IO CFloat

-- | The scale of the output, 1 when none has been set.
outputScale :: (MonadIO m) => Ptr Output -> m Float
outputScale output = liftIO $ realToFrac <$> c_outputScale output
