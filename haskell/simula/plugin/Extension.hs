{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension. It only says which classes to register; the
-- rest comes from "Godot.Extension".
module Extension () where

import Control.Monad.IO.Class (liftIO)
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

-- | The display server which the game runs on: the one of the host, as it was chosen with
-- @--display-driver@ before, or none.
data Backend = Wayland | X11 | Headless

-- | The name Godot gives the display driver.
driverName :: Backend -> String
driverName Wayland = "wayland"
driverName X11 = "x11"
driverName Headless = "headless"

-- | Wayland if a compositor answers, else X11 if DISPLAY is set, else headless, as Godot needs a host
-- display to open a window and only the headless display server starts without one.
detectBackend :: IO Backend
detectBackend = do
  display <- wlDisplayConnect nullPtr
  if display /= nullPtr
    then wlDisplayDisconnect display >> pure Wayland
    else maybe Headless (const X11) <$> lookupEnv "DISPLAY"

early :: Early
early version = do
  settings <- projectSettingsSingleton
  before <- projectSettingsGetSetting settings "display/display_server/driver.linuxbsd" (VariantString "<unset>")
  backend <- liftIO detectBackend
  gdPrint (VariantString "[EARLY] ran at servers level, engine") [VariantString version, VariantString "driver.linuxbsd was", before, VariantString "backend:", VariantString (driverName backend)]
  -- Always set, not only without a host: the setting can come from the project of an export, which
  -- was made where no host display was (a sandbox), and would keep the game headless on a desktop.
  -- A --display-driver on the command line still wins over it.
  projectSettingsSetSetting settings "display/display_server/driver.linuxbsd" (VariantString (driverName backend))

$(exportExtensionEarly "godot_haskell_entry" 'early 'setup)
