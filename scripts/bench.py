#!/usr/bin/env python3
"""Runs the benchmark of the compositor (`just bench` runs it).

What it needs and how it is told what to do is in the README and in haskell/simula/bench/Bench.hs.
"""

import os
import subprocess
import sys
from pathlib import Path

os.chdir(Path(__file__).resolve().parent.parent)

if __name__ == "__main__":
    sys.exit(
        subprocess.run(
            ["cabal", "bench", "simula", "--enable-benchmarks"], check=False
        ).returncode
    )
