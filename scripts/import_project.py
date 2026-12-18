#!/usr/bin/env python3
"""Imports the Godot project; required once after a fresh checkout (`just import`).

Without the extension list, Godot crashes on the first import of a project whose extension
registers a class (godotengine/godot#111645).
"""

import sys

from common import ROOT, run

if __name__ == "__main__":
    godot = ROOT / "godot" / ".godot"
    godot.mkdir(parents=True, exist_ok=True)
    (godot / "extension_list.cfg").write_text("res://simula.gdextension\n")
    sys.exit(
        run("godot", "--headless", "--xr-mode", "off", "--path", "./godot", "--import")
    )
