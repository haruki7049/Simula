#!/usr/bin/env python3
"""Builds the scene without a headset or a window, and checks it (`just smoke` runs it).

The output is checked too, as Godot also exits with 0 when the extension fails to load.
"""

import os
import subprocess
import sys
from pathlib import Path

os.chdir(Path(__file__).resolve().parent.parent)


def main() -> int:
    environment = {**os.environ, "SIMULA_DEBUG": "smoke"}
    game = subprocess.Popen(
        [
            "godot",
            "--headless",
            "--xr-mode",
            "off",
            "--path",
            "./godot",
            "--quit-after",
            "1000",
        ],
        env=environment,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        errors="replace",
    )
    # The output goes to the terminal as it comes, and is kept to be checked
    lines = []
    assert game.stdout is not None
    for line in game.stdout:
        sys.stdout.write(line)
        lines.append(line)
    status = game.wait()

    if status != 0:
        print(f"smoke: the game quit with the exit code {status}", file=sys.stderr)
        return 1
    if not any("[SMOKE] PASS" in line for line in lines):
        print("smoke: the output does not say [SMOKE] PASS", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
