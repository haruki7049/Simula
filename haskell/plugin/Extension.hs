{-# LANGUAGE TemplateHaskell #-}

-- | Entry point of the extension. It only says which classes to register; the
-- rest comes from "Godot.Extension".
module Extension () where

import Game (tenpo)
import Godot.Class (registerClass)
import Godot.Extension (Setup, exportExtension)
import Godot.Utility (gdPrint)
import Godot.Variant (Variant (VariantString))

setup :: Setup
setup version = do
  unregister <- registerClass (tenpo version)
  gdPrint (VariantString "[HASKELL] Registered the Simula class.") []
  pure unregister

$(exportExtension "godot_haskell_entry" 'setup)
