{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension. It only says which classes to register; the
-- rest comes from "Godot.Extension".
module Extension () where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Maybe (isJust)
import Foreign.C.String (CString)
import Foreign.Ptr (Ptr, nullPtr)
import Godot.Class (registerClass)
import Godot.Classes.P (projectSettingsGetSetting, projectSettingsSetSetting, projectSettingsSingleton)
import Godot.Extension (Early, Setup, exportExtensionEarly)
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantString))
import Simula (simula)
import System.Environment (lookupEnv)
import System.Posix.Signals (Handler (Default), installHandler, sigINT)

setup :: Setup
setup _ = do
  -- The RTS of Haskell takes SIGINT and throws it into the callback which happens to run, so Ctrl-C
  -- would be reported as an error of a frame and the game would not quit
  _ <- liftIO (installHandler sigINT Default Nothing)
  unregister <- registerClass simula
  gdPrint (VariantString "[HASKELL] Registered the Simula class.") []
  pure unregister

foreign import ccall unsafe "wl_display_connect"
  wlDisplayConnect :: CString -> IO (Ptr ())

foreign import ccall unsafe "wl_display_disconnect"
  wlDisplayDisconnect :: Ptr () -> IO ()

-- | Whether a host display (Wayland, or X11 through DISPLAY) is reachable. Godot needs one to open a
-- window; without it the headless display server is the only one which starts.
hostDisplayAvailable :: IO Bool
hostDisplayAvailable = do
  display <- wlDisplayConnect nullPtr
  if display /= nullPtr
    then wlDisplayDisconnect display >> pure True
    else isJust <$> lookupEnv "DISPLAY"

early :: Early
early version = do
  settings <- projectSettingsSingleton
  before <- projectSettingsGetSetting settings "display/display_server/driver.linuxbsd" (VariantString "<unset>")
  hasHost <- liftIO hostDisplayAvailable
  gdPrint (VariantString "[EARLY] ran at servers level, engine") [VariantString version, VariantString "driver.linuxbsd was", before, VariantString "host display:", VariantString (if hasHost then "yes" else "no")]
  -- With a host display the default driver stays, so the renderer and the windows work as before
  unless hasHost $
    projectSettingsSetSetting settings "display/display_server/driver.linuxbsd" (VariantString "headless")

$(exportExtensionEarly "godot_haskell_entry" 'early 'setup)
