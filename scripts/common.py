"""What the scripts of this directory have in common: they run in the root of the repository."""

import os
import subprocess
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent


def enter_root() -> None:
    os.chdir(ROOT)


def run(*command: str) -> int:
    """Runs the command in the root of the repository, and gives its exit code."""
    enter_root()
    return subprocess.run(command, check=False).returncode


def replace_with(*command: str) -> None:
    """Becomes the command, in the root of the repository: for a program which is used by hand
    (the game, the editor, ghcid), which then has the terminal and the signals as if it was run
    by itself."""
    enter_root()
    os.execvp(command[0], list(command))
