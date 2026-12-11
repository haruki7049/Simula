{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension. It only says which classes to register; the
-- rest comes from "Godot.Extension".
module Extension () where

import Control.Monad.IO.Class (liftIO)
import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantString))
import Simula (simula)
import System.Posix.Signals (Handler (Default), installHandler, sigINT)

setup :: Setup
setup _ = do
  -- The RTS of Haskell takes SIGINT and throws it into the callback which happens to run, so Ctrl-C
  -- would be reported as an error of a frame and the game would not quit
  _ <- liftIO (installHandler sigINT Default Nothing)
  unregister <- registerClass simula
  gdPrint (VariantString "[HASKELL] Registered the Simula class.") []
  pure unregister

$(exportExtension "godot_haskell_entry" 'setup)
