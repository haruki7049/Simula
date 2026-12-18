#!/usr/bin/env python3
"""Builds the plugin and installs it into godot/bin/linux (`just build` runs it)."""

import shutil
import subprocess
import sys

from common import run

PLUGIN = "simula:simula-plugin"


def main() -> int:
    status = run("cabal", "build", "all")
    if status != 0:
        return status
    # Where cabal has put the library which it built
    listed = subprocess.run(
        ["cabal", "list-bin", PLUGIN], capture_output=True, text=True, check=False
    )
    if listed.returncode != 0:
        sys.stderr.write(listed.stderr)
        return listed.returncode
    shutil.copy(listed.stdout.strip(), "./godot/bin/linux")
    return 0


if __name__ == "__main__":
    sys.exit(main())
