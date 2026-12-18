#!/usr/bin/env python3
"""Runs the tests (`just test` builds the plugin first): the pure functions, and the end-to-end
tests (simula-e2e), which run the game on cage and copy and paste with wl-copy and wl-paste.

They need the plugin, which `build` installs, and are skipped, with the reason, when cage, Vulkan
with llvmpipe, or the like is missing.
"""

import sys

from common import run

if __name__ == "__main__":
    sys.exit(run("cabal", "test", "all"))
