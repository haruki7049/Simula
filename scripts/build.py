#!/usr/bin/env python3
"""Builds the plugin and installs it into godot/bin/linux (`just build` runs it).

--source is the library which cabal has built (`cabal list-bin simula:simula-plugin`).
"""

import argparse
import os
import shutil
import subprocess
import sys
from pathlib import Path

os.chdir(Path(__file__).resolve().parent.parent)


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--source", required=True, help="the library of the plugin")
    arguments = parser.parse_args()

    built = subprocess.run(["cabal", "build", "all"])
    if built.returncode != 0:
        return built.returncode
    shutil.copy(arguments.source, "./godot/bin/linux")
    return 0


if __name__ == "__main__":
    sys.exit(main())
